(* A very simple tester for cpdf. *)
open Pdfutil

let loud = true

(* Per-domain mutable state. Each new domain starts with a copy of its parent's
   value, so state set before a parallel section is seen by the workers. *)
let dls_ref v = Domain.DLS.new_key ~split_from_parent:Fun.id (fun () -> v)
let get = Domain.DLS.get
let set = Domain.DLS.set

let source = dls_ref (match Sys.getenv_opt "CPDFTEST_SOURCE" with Some x -> x | None -> "PDFTests")

(* Root folder for all results. Set CPDFTEST_DEST to put it elsewhere. *)
let results_root =
  match Sys.getenv_opt "CPDFTEST_DEST" with Some x when x <> "" -> x | _ -> "PDFResults"

let destination = dls_ref results_root

let current_test = dls_ref ""

(* Number of parallel jobs. Set CPDFTEST_JOBS to override; 1 = sequential. *)
let jobs =
  let n =
    match Sys.getenv_opt "CPDFTEST_JOBS" with
    | Some s -> (try int_of_string s with _ -> 1)
    | None -> Domain.recommended_domain_count ()
  in
    max 1 (min n 120)

(* Failures, newest first. Only ever touched by the main domain. *)
let failures = ref []

(* When running as a parallel task, all output (ours and that of the commands
   we run) is captured into a context, and replayed in order by the main
   domain once the task is complete. *)
type chunk = Out of string | Err of string

type ctx =
  {mutable chunks : chunk list; (* newest first *)
   mutable fails : (string * string * int) list} (* newest first *)

let ctx_key : ctx option Domain.DLS.key = Domain.DLS.new_key (fun () -> None)

let emit s =
  match get ctx_key with
  | None -> Stdlib.print_string s
  | Some c -> c.chunks <- Out s :: c.chunks

let print_string = emit
let print_endline s = emit s; emit "\n"; if get ctx_key = None then flush stdout
let print_newline () = print_endline ""
let printf fmt = Printf.ksprintf emit fmt

let replay ctx =
  List.iter
    (function Out s -> Stdlib.print_string s | Err s -> flush stdout; prerr_string s; flush stderr)
    (List.rev ctx.chunks);
  flush stdout;
  failures := ctx.fails @ !failures

let read_and_remove f =
  let s = In_channel.with_open_bin f In_channel.input_all in
    (try Sys.remove f with _ -> ());
    s

let emit_err s =
  match get ctx_key with
  | None -> flush stdout; prerr_string s; flush stderr
  | Some c -> c.chunks <- Err s :: c.chunks

(* Commands are argument lists, run directly rather than through a shell, so
   that no quoting is needed, and they work the same way on Unix and Windows.
   We also avoid Sys.command, since macOS's system() holds a global lock for
   the duration of the child, serialising all parallel commands. *)

(* Quote an argument for display, so that logged command lines can be pasted
   into a shell. *)
let show_arg s =
  let safe = function
    | 'a'..'z' | 'A'..'Z' | '0'..'9'
    | '-' | '_' | '.' | '/' | ',' | ':' | '=' | '+' | '@' | '%' -> true
    | _ -> false
  in
    if s <> "" && String.for_all safe s then s else Filename.quote s

let show_command ?stdout args =
  String.concat " " (List.map show_arg args)
  ^ match stdout with None -> "" | Some f -> " >" ^ show_arg f

(* Split a string into words using POSIX shell quoting rules ('...', "..." and
   backslash), without any expansion. This lets the test table below be
   written as shell-style strings, independent of platform. *)
let words s =
  let n = String.length s in
  let b = Buffer.create 64 in
  let ws = ref [] and started = ref false in
  let add c = started := true; Buffer.add_char b c in
  let finish () =
    if !started then (ws := Buffer.contents b :: !ws; Buffer.clear b; started := false)
  in
  let unterminated () = failwith ("words: unterminated quote in " ^ s) in
  let rec plain i =
    if i >= n then finish () else
      match s.[i] with
      | ' ' | '\t' | '\n' -> finish (); plain (i + 1)
      | '\'' -> started := true; single (i + 1)
      | '"' -> started := true; double (i + 1)
      | '\\' when i + 1 < n -> if s.[i + 1] <> '\n' then add s.[i + 1]; plain (i + 2)
      | c -> add c; plain (i + 1)
  and single i =
    if i >= n then unterminated () else
      match s.[i] with '\'' -> plain (i + 1) | c -> add c; single (i + 1)
  and double i =
    if i >= n then unterminated () else
      match s.[i] with
      | '"' -> plain (i + 1)
      | '\\' when i + 1 < n && String.contains "$`\"\\\n" s.[i + 1] ->
          if s.[i + 1] <> '\n' then add s.[i + 1]; double (i + 2)
      | c -> add c; double (i + 1)
  in
    plain 0;
    List.rev !ws

(* Quote a string so that [words] reads it back as a single word. *)
let sh_quote s =
  "'" ^ String.concat "'\\''" (String.split_on_char '\'' s) ^ "'"

let write_fd fd s = ignore (Unix.write_substring fd s 0 (String.length s))

(* Run a command with the given stdout / stderr, returning its exit code. *)
let spawn args out err =
  let prog = match args with p :: _ -> p | [] -> invalid_arg "spawn" in
    match Unix.create_process prog (Array.of_list args) Unix.stdin out err with
    | exception Unix.Unix_error (e, _, _) ->
        write_fd err (prog ^ ": " ^ Unix.error_message e ^ "\n");
        127
    | pid ->
        let rec wait () =
          try snd (Unix.waitpid [] pid) with Unix.Unix_error (Unix.EINTR, _, _) -> wait ()
        in
          match wait () with Unix.WEXITED n -> n | _ -> 255

(* As spawn, but optionally sending stdout to the file [stdout]. *)
let run ?stdout args out err =
  match stdout with
  | None -> spawn args out err
  | Some f ->
      match Unix.openfile f [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC; Unix.O_CLOEXEC] 0o644 with
      | exception Unix.Unix_error (e, _, _) ->
          write_fd err (f ^ ": " ^ Unix.error_message e ^ "\n");
          1
      | fd -> Fun.protect ~finally:(fun () -> Unix.close fd) (fun () -> spawn args fd err)

let command_and_print ?stdout args =
  match get ctx_key with
  | None -> Stdlib.(flush stdout; flush stderr); run ?stdout args Unix.stdout Unix.stderr
  | Some ctx ->
      let o = Filename.temp_file "cpdftest" ".out" in
      let e = Filename.temp_file "cpdftest" ".err" in
      let r =
        let fo = Unix.openfile o [Unix.O_WRONLY; Unix.O_TRUNC; Unix.O_CLOEXEC] 0o600 in
        let fe = Unix.openfile e [Unix.O_WRONLY; Unix.O_TRUNC; Unix.O_CLOEXEC] 0o600 in
          Fun.protect
            ~finally:(fun () -> Unix.close fo; Unix.close fe)
            (fun () -> run ?stdout args fo fe)
      in
      let os = read_and_remove o and es = read_and_remove e in
        if os <> "" then ctx.chunks <- Out os :: ctx.chunks;
        if es <> "" then ctx.chunks <- Err es :: ctx.chunks;
        r

let record_failure c r =
  let f = (get current_test, c, r) in
    match get ctx_key with
    | None -> failures := f :: !failures
    | Some ctx -> ctx.fails <- f :: ctx.fails

let command ?stdout args =
  let c = show_command ?stdout args in
  print_endline c;
  let r = command_and_print ?stdout args in
    if r <> 0 then record_failure c r;
    r

let copy_file src dst =
  In_channel.with_open_bin src
    (fun ic ->
       Out_channel.with_open_bin dst
         (fun oc ->
            let buf = Bytes.create 65536 in
            let rec loop () =
              match In_channel.input ic buf 0 (Bytes.length buf) with
              | 0 -> ()
              | n -> Out_channel.output oc buf 0 n; loop ()
            in
              loop ()))

(* Copy a file, logged and recorded like a command. *)
let copy src dst =
  let c = show_command ["cp"; src; dst] in
  print_endline c;
  try copy_file src dst; 0 with Sys_error m ->
    emit_err ("cp: " ^ m ^ "\n");
    record_failure c 1;
    1

(* Map [f] over [xs] using [jobs] worker domains. Output from each task is
   captured and printed in the original order as soon as it, and all tasks
   before it, are complete. Tasks for which [first] is true are started before
   the others (use it for long tasks near the end of the list, to avoid a long
   tail), without changing the output order. If already inside a task, runs
   sequentially. *)
let parallel_map ?(first = fun _ -> false) f xs =
  if jobs <= 1 || get ctx_key <> None then List.map f xs else
  let tasks = Array.of_list xs in
  let n = Array.length tasks in
  let results = Array.make n None in
  let schedule =
    let is = List.init n Fun.id in
    let a, b = List.partition (fun i -> first tasks.(i)) is in
      Array.of_list (a @ b)
  in
  let next = Atomic.make 0 in
  let m = Mutex.create () and cond = Condition.create () in
  let rec worker () =
    let k = Atomic.fetch_and_add next 1 in
      if k < n then
        begin
          let i = schedule.(k) in
          let ctx = {chunks = []; fails = []} in
            set ctx_key (Some ctx);
            let r = try Ok (f tasks.(i)) with e -> Error e in
              set ctx_key None;
              Mutex.protect m (fun () -> results.(i) <- Some (ctx, r); Condition.broadcast cond);
              worker ()
        end
  in
  let domains = List.init (min jobs n) (fun _ -> Domain.spawn worker) in
  let out = Array.make n None in
    for i = 0 to n - 1 do
      let ctx, r =
        Mutex.protect m
          (fun () ->
             let rec wait () =
               match results.(i) with Some x -> x | None -> Condition.wait cond m; wait ()
             in
               wait ())
      in
        replay ctx;
        out.(i) <- Some r
    done;
    List.iter Domain.join domains;
    List.map (function Some (Ok v) -> v | Some (Error e) -> raise e | None -> assert false) (Array.to_list out)

let parallel_iter ?first f xs = ignore (parallel_map ?first f xs)

let foldername s =
  implode (lose (eq '-') (explode s))

(* Scratch files for the special tests go in a directory per test and per
   file, beside the results directory (not in it, so that they are not
   compared by the regression tester). The paths are deterministic, so that
   the logs of two runs can be compared. *)
let scratch_root =
  let d = Filename.dirname results_root and b = Filename.basename results_root ^ "Scratch" in
    if d = Filename.current_dir_name then b else Filename.concat d b

let rec mkdir_p d =
  if not (Sys.file_exists d) then
    begin
      mkdir_p (Filename.dirname d);
      try Unix.mkdir d 0o777 with Unix.Unix_error (Unix.EEXIST, _, _) -> ()
    end

let rec remove_tree p =
  if Sys.is_directory p then
    begin
      Array.iter (fun f -> remove_tree (Filename.concat p f)) (Sys.readdir p);
      Sys.rmdir p
    end
  else
    Sys.remove p

(* A fresh, empty scratch directory for file [f] of the current test. Returns
   a function giving the path of a scratch file in it. *)
let scratch f =
  let d = Filename.concat scratch_root (Filename.concat (foldername (get current_test)) f) in
    if Sys.file_exists d then remove_tree d;
    mkdir_p d;
    fun name -> Filename.concat d name

let print_failure_summary () =
  let fs = List.rev !failures in
    printf "\n\n%s\nFAILURE SUMMARY\n%s\n" (String.make 80 '=') (String.make 80 '=');
    if fs = [] then print_string "No failures.\n" else
      begin
        List.iter
          (fun (t, c, r) -> printf "[%s] exit code %i: %s\n" t r c)
          fs;
        printf "\n%i command(s) failed.\n" (List.length fs)
      end;
    flush stdout

(* Do a single test, returning the name / exit code pair. The TEST line is
   parsed by the regression tester. *)
let test executable range prename postname name =
  printf "TEST pre=%s, post=\"%s\"\n%!" prename postname;
  let args = words prename @ [name] @ words range @ ["-o"; postname] in
    if loud then (print_string (" " ^ show_command args); print_newline ());
    let f, r = name, command (executable :: args) in
      if r > 0 && prename = "-squeeze" then
        begin
          printf "Copying failed file %s to %s\n" name postname;
          ignore (copy name postname);
        end;
      (f, r)

(* Get a directory listing for a given directory. *)
let dir_listing directory =
  Array.to_list (Sys.readdir directory)

(* Explanation for each code. *)
let name_of_code = function
  | 0 -> "Success"
  | n -> "Test Failed with code " ^ string_of_int n

(* Double seperator line *)
let line =
  implode (many '=' 80) ^ "\n"

(* Does a string represent a plausible PDF file name? *)
let ispdf s =
  match rev (explode s) with
  | 'f'::'d'::'p'::'.'::_
  | 'F'::'D'::'P'::'.'::_ -> true
  | _ -> false

let exec = if Sys.os_type = "Unix" then ref "cpdf" else ref "cpdf.exe"
and out leaf = get destination ^ "/" ^ leaf

(* Read and write *)
let tests =
  [(* Chapters 1 & 2 *)
   "readwrite",
    ("", "");
   "-i",
    ("-i hello.pdf", "");
   "-idir",
    ("-idir idir", "");
   "version",
    ("-version", "");
   "firstpage",
    ("-process-struct-trees", "1");
   "reverse",
    ("", "reverse");
   "pagelabel",
    ("", "'[1]-[1]'");
   "createobjstm",
    ("-create-objstm -no-preserve-objstm", "");
   "preservecreateobjstm",
   ("-create-objstm", "");
   "-change-id", ("-change-id", "");
   "-remove-id", ("-remove-id", "");
   "-l", ("-l", "");
   "-keep-l", ("-keep-l", "");
   "-l-objstm", ("-l -create-objstm -no-preserve-objstm", "");
   "-l-decompress", ("-l -decompress", "");
   "-l-decrypt-force", ("-l -decrypt-force", "");
   "-l-encrypt-128", ("-l -encrypt 128bit owner \"\"", "");
   "-l-encrypt-aes-256", ("-l -encrypt AES256 owner \"\"", "");
   "-args", ("-args args.txt", "");
   "-args-json", ("-args-json args.json", "");
   "AND", ("", "-add-text \"FOO\" AND -add-text \"BAR\"");
   "-split-max", ("-split-max 200kb -decrypt-force -recrypt", "");
   (* Chapter 3: Pages *)
   "-scale-to-fit", ("-scale-to-fit a3portrait -scale-to-fit-scale 0.9", "");
   "-stretch", ("-stretch a4landscape", "");
   "-center-to-fit", ("-center-to-fit a3landscape -prerotate", "");
   "-scale-contents", ("-scale-contents 2", "");
   "-mediabox", ("-mediabox \"200 200 400 500\"", "");
   "-scale-page",
    ("-scale-page \"2 3\"", "");
   "-shift",
    ("-shift \"20mm 0mm\"", "");
   "-shift-boxes",
    ("-shift-boxes \"20mm 0mm\"", "");
   "-rotate",
    ("-rotate 90", "");
   "-rotate-by",
    ("-rotateby 90", "");
   "-rotate-contents",
    ("-rotate-contents 30", "");
   "-upright",
    ("-upright", "");
   "-hflip",
    ("-hflip", "");
   "-vflip",
    ("-vflip", "");
   "-crop",
    ("-crop \" 100 100 200 200\" -keep-version -range 1-1", "");
   "-remove-crop",
    ("-remove-crop", "");
   "-frombox",
    ("-frombox /CropBox -tobox /MediaBox -mediabox-if-missing", "");
   (* Chapter 4: Encryption *)
   "-encrypt-40",
   ("-encrypt 40bit owner \"\"", "");
   "-encrypt-128",
   ("-encrypt 128bit owner \"\"", "");
   "-encrypt-aes",
   ("-encrypt AES owner \"\"", "");
   "-encrypt-aes-256",
   ("-encrypt AES256 owner \"\"", "");
   "-encrypt-aes-256-iso",
   ("-encrypt AES256ISO owner \"\"", "");
   "-decrypt-aes",
   ("-decrypt owner=password", "");
   (* Chapter 5: Compression *)
   "-compress",
    ("-compress", "");
   "-decompress",
    ("-decompress", "");
   "-decompress-with-jbig2",
    ("-decompress -jbig2dec jbig2dec", "");
   "-squeeze", ("-squeeze", "");

   "-squeeze-log-to", ("-squeeze -squeeze-log-to " ^ sh_quote (results_root ^ "/squeeze_log.txt"), "");
   (* Chapter 6: Bookmarks *)
   "-list-bookmarks",
    ("-list-bookmarks -utf8", "");
   "-remove-bookmarks",
    ("-remove-bookmarks", "");
   "-add-bookmarks",
    ("-add-bookmarks bookmarks.txt -keep-l", "");
   "-list-bookmarks-json", ("-list-bookmarks-json", "");
   "-list-bookmarks-json-preserve-actions", ("-list-bookmarks-json -preserve-actions", "");
   (* Chapter 7: Presentations *)
   "-presentation",
    ("-presentation -trans Split -duration 10", "");
   (* Chapter 8: Logos, watermarks and stamps *)
   "-stamp-on",
    ("-stamp-on hello.pdf", "");
   "-stamp-on-fast",
    ("-stamp-on hello.pdf -fast", "");
   "-stamp-under",
    ("-stamp-under hello.pdf -scale-stamp-to-fit", "");
   "-stamp-under-fast",
    ("-stamp-under hello.pdf -fast -scale-stamp-to-fit", "");
   "-combine-pages",
    ("-combine-pages logo.pdf", "");
   "-combine-pages-fast",
    ("-combine-pages logo.pdf -fast", "");
   "-add-text",
    ("-add-text \"%Bookmark1 UTF8: è - bates %Bates, %URL[coherentpdf|https://www.coherentpdf.com/] %Label of %EndPage %Roman %roman %a %A %b %B %d\
%e %H %I %j %m %M %p %S %T %u %w %Y %%  -\" -bates 10 \
-bates-pad-to 3 -font Times-Bold -topleft \"10 20\" -prerotate ", " -bates-at-range 1 ");
   "-add-text-multiline",
    ("-add-text \"This is\\nmultline\\ntext\" -justify-right -topline -center \
    -underneath -line-spacing 10 -relative-to-cropbox -decrypt-force", "");
   "-add-text-trim",
    ("-add-text \"This is\\nmultline\\ntext\" -justify-right -topline -center \
    -underneath -line-spacing 10 -relative-to-trimbox -decrypt-force", "");
    ("-add-text-ttf",
    ("-load-ttf 'A=./fonts/NotoSans-Black.ttf' -font A -add-text foo ", ""));
    ("-embed-std14",
    ("-embed-std14 fonts/ -add-text foo ", ""));
   "-remove-text",
    ("-remove-text", "");
   ("-add-rectangle",
    ("-add-rectangle \"300 200\"", ""));
   (* Chapter 9: Multipage facilities *)
   "-twoup", ("-twoup", "");
   "-twoup-fast", ("-twoup -fast", "");
   "-pad-before", ("-pad-before", "1");
   "-pad-after", ("-pad-after", "1");
   "-twoup-stack", ("-twoup-stack", "");
   "-twoup-stack-fast", ("-twoup-stack -fast", "");
   "-pad-every", ("-pad-every 2", "");
   "-pad-with", ("-pad-every 2 -pad-with hello.pdf", "");
   "-pad-multiple", ("-pad-multiple 8", "");
   "-pad-multiple-before", ("-pad-multiple-before 8", "");

   (* Chapter 10: Annotations *)
   "-list-annotations",
    ("-list-annotations", "");
   "-copy-annotations",
    ("-copy-annotations annots.pdf", "");
   "-remove-annotations",
    ("-remove-annotations", "");
   "-set-annotations",
    ("-set-annotations annots.json", "");
   (* Chapter 11: Document Information and Metadata *)
   "-list-fonts",
    ("-list-fonts", "");
   "-list-fonts-json",
    ("-list-fonts-json", "");
   "-info",
    ("-info -gs gs -gs-malformed ", "-raw");
   "-info-json",
    ("-info-json -mm", "-raw");
   "-sig-info",
    ("-sig-info", "");
   "-sig-info-json",
    ("-sig-info", "-json");
   "-set-title-also",
    ("-set-title frøgs -also-set-xmp", "");
   "-set-title-just",
    ("-set-title frogs -just-set-xmp", "");
   "-set-titleUTF8",
    ("-set-title frogs -utf8", "");
   "-set-titleraw",
    ("-set-title frogs -raw", "");
   "-set-titlestripped",
    ("-set-title frogs -stripped", "");
   "-set-create", ("-set-create D:19970915110347-08'00' -also-set-xmp", "");
   "-set-language", ("-set-language 'en-GB'", "");
   "-set-page-layout",
    ("-set-page-layout TwoColumnLeft", "");
   "-set-page-mode",
    ("-set-page-mode FullScreen", "");
   "-set-non-full-screen-page-mode", ("-set-non-full-screen-page-mode UseOutlines", "");
   "-open-at-page-custom", ("-open-at-page-custom \"[1 /Fit]\"", "");
   "-hide-toolbar",
    ("-hide-toolbar true", "");
   "-set-metadata",
    ("-set-metadata bookmarks.txt", "");
   "-remove-metadata",
    ("-remove-metadata", "");
   "-remove-all-metadata",
    ("-remove-all-metadata", "");
   "-print-metadata",
    ("-print-metadata", "");
   "-page-info", ("-page-info -in", "");
   "-page-info-json", ("-page-info-json", "");
   "-pages", ("-pages", ""); 
   "-add-page-labels", ("-add-page-labels -label-style UppercaseRoman", ""); 
   "-remove-page-labels", ("-remove-page-labels", ""); 
   "-composition", ("-composition", "");
   "-composition-json", ("-composition-json", "");
   (* Chapter 12: File attachments *)
   "-attach-file",
    ("-attach-file bookmarks.txt", "");
   "-remove-files",
    ("-remove-files","");
   "-list-attached-files", ("-list-attached-files -error-on-malformed", "");
   "-list-attached-files-json", ("-list-attached-files -json -error-on-malformed", "");
   "-dump-attachments", ("-dump-attachments", "");
   (* Chapter 13. Images *)
   "-image-resolution", ("-image-resolution 400", "");
   "-image-resolution-json", ("-image-resolution-json 400", "");
   "-image-resolution-max", ("-image-resolution 400000000", "");
   "-extract-images", ("-extract-images -dedup-perpage", "");
   "-extract-images-merge-masks", ("-extract-images -dedup-perpage -merge-masks", "");
   "-extract-images-inline", ("-extract-images -inline -dedup-perpage", "");
   "-extract-images-raw", ("-extract-images -raw", "");
   "-extract-images-p2p", ("-extract-images -dedup", "");
   "-extract-single-image", ("-extract-single-image 1", "");
   "-list-images", ("-list-images", "");
   "-list-images-inline", ("-list-images -inline", "");
   "-list-images-json", ("-list-images-json", "");
   "-list-images-used", ("-list-images-used", "");
   "-list-images-used-inline", ("-list-images-used -inline", "");
   "-list-images-used-json", ("-list-images-used-json", "");
   "-process-images-jpeg", ("-decrypt-force -im magick -process-images-info -process-images -jpeg-to-jpeg 65 -lossless-to-jpeg 65", "");
   "-process-images-jpeg2000", ("-decrypt-force -im magick -process-images-info -process-images -jpeg2000-to-jpeg2000 65 -lossless-to-jpeg2000 100", "");
   "-process-images-jpeg-resample", ("-decrypt-force -im magick -process-images-info -process-images -jpeg-to-jpeg 70 -jpeg-to-jpeg-scale 50", "");
   "-process-images-jpeg-resample-dpi", ("-decrypt-force -im magick -process-images-force -process-images-info -process-images -jpeg-to-jpeg 70 -jpeg-to-jpeg-dpi 100", "");
   "-process-images-lossless", ("-resample-interpolate -process-images-info -decrypt-force -im magick -process-images -lossless-resample 50", "");
   "-process-images-lossless-dpi", ("-resample-interpolate -process-images-info -decrypt-force -im magick -process-images -lossless-resample-dpi 50", "");
   "-process-images-jbig2-lossless", ("-process-images -process-images-info -decrypt-force -1bpp-method JBIG2 -jbig2enc jbig2", "");
   "-process-images-jbig2-lossy", ("-process-images -process-images-info -decrypt-force -jbig2-lossy-threshold 0.8 -1bpp-method JBIG2Lossy -jbig2enc jbig2", "");
   "-process-images-ccitt", ("-process-images -process-images-info -decrypt-force -1bpp-method CCITT -jbig2dec jbig2dec", "");
   "-process-images-ccittg4", ("-process-images -process-images-info -decrypt-force -1bpp-method CCITTG4", "");
   (* Chapter 14. Fonts *)
   "-remove-fonts", ("-remove-fonts", "");
   "-missing-fonts", ("-missing-fonts", "");
   "-remove-fonts", ("-remove-fonts", "");
   "-extract-font", ("-extract-font 1,/F1", "");
   (* Chapter 15. PDF and JSON *)
   "-output-json", ("-output-json", "");
   "-output-json-utf8", ("-output-json -utf8", "");
   "-output-json-parse", ("-output-json -output-json-parse-content-streams", "");
   (* Chapter 16. Optional Content Groups *)
   "-ocg-list", ("-ocg-list", "");
   "-ocg-list-json", ("-ocg-list-json", "");
   (* Chapter 17. Creating new PDFs *)
   "-png", ("-subformat PDF/UA-1 -title foo -png images/png.png", "");
   "-jpeg", ("-jpeg images/jpg.jpg", "");
   (* Chapter 18. Drawing on PDFs *)
   "-draw", ("", "-draw -push -to '100 100' -line '200 200' -stroke -pop -bt -text Text -et");
   "-draw-struct-tree", ("", "-draw-struct-tree -draw -push -to '100 100' -line '200 200' -stroke -pop -bt -text Text -et");
   (* Chapter 19. Miscellaneous *)
   "-draft",
    ("-draft -boxes", "");
   "-draft-remove-only",
    ("-draft -draft-remove-only /Foo", "");
   "-blacktext",
    ("-blacktext","");
   "-blacklines",
    ("-blacklines","");
   "-blackfills",
    ("-blackfills","");
   "-thinlines",
    ("-thinlines \"5mm\"","");
   "-clean",
    ("-clean -gs gs -gs-malformed","");
   "-set-version",
    ("-set-version 6","");
   "-copy-id-from",
   ("-copy-id-from hello.pdf","");
   "-list-spot-colors", ("-list-spot-colors", "");
   "-print-page-labels", ("-print-page-labels", "");
   "-print-page-labels-json", ("-print-page-labels-json", "");
   "-remove-dict-entry", ("-remove-dict-entry /Foo", "");
   "-replace-obj", ("-replace-obj /Root/MarkInfo/Marked=true", "");
   "-producer", ("-producer THEPRODUCER", "");
   "-creator", ("-creator THECREATOR", "");
   "-remove-duplicate-fonts", ("-remove-duplicate-fonts", "");
   "-show-boxes", ("-show-boxes", "");
   "-remove-clipping", ("-remove-clipping", "");
   "-create-pdf", ("-create-pdf -create-pdf-papersize a4portrait -create-pdf-pages 20", "");
   "-create-pdf-ua-1", ("-create-pdf-ua-1 doc -create-pdf-papersize a4portrait -create-pdf-pages 20", "");
   "-create-pdf-ua-2", ("-create-pdf-ua-2 doc -create-pdf-papersize a4portrait -create-pdf-pages 20", "");
   "-remove-all-text", ("-remove-all-text", "");
   "-embed-missing-fonts", ("-embed-missing-fonts -gs gs", "");
   "-trim-marks", ("-trim-marks", "");
   "-remove-cropbox", ("-remove-cropbox", "");
   "-remove-trimbox", ("-remove-trimbox", "");
   "-remove-bleedbox", ("-remove-bleedbox", "");
   "-remove-artbox", ("-remove-artbox", "");
   "-hard-box", ("-hard-box /BleedBox", "");
   "-cropbox", ("-cropbox \"200 200 400 400\"", "");
   "-artbox", ("-artbox \"200 200 400 400\"", "");
   "-bleedbox", ("-bleedbox \"200 200 400 400\"", "");
   "-trimbox", ("-trimbox \"200 200 400 400\"", "");
   "-set-metadata-date", ("-set-metadata-date \"2019-01-01T00:00+01:01\"","");
   "-create-metadata", ("-create-metadata", "");
   "-impose-xy", ("-impose-linewidth 2 -impose-margin 20 -impose-spacing 10 -impose-xy \"3 3\"", "");
   "-impose", ("-impose-linewidth 2 -impose-margin 20 -impose-spacing 10 -impose a0landscape", "");
   "-list-annotations-json", ("-list-annotations-json", "");
   "-print-dict-entry", ("-print-dict-entry '/URI'", "");
   "-table-of-contents", ("-table-of-contents -toc-dot-leaders", "");
   "-chop", ("-chop '1 3'", "");
   "-chop-h", ("-chop-h 200", "");
   "-chop-v", ("-chop-v 200", "");
   (* Chapter X. Internal or undocumented or recently added. Move before release.*)
   "-remove-procsets", ("-remove-procsets", "");
   "-remove-output-intents", ("-remove-output-intents", "");
   "-remove-page-piece", ("-remove-page-piece", "");
   "-remove-article-threads", ("-remove-article-threads", "");
   "-remove-web-capture", ("-remove-web-capture", "");
   "-verify-pdfua", ("-verify 'PDF/UA-1(matterhorn)'", "");
   "-verify-pdfua-json", ("-verify 'PDF/UA-1(matterhorn)' -json", "");
   "-verify-pdfua-single", ("-verify 'PDF/UA-1(matterhorn)' -verify-single '28-012' -json", "");
   "-print-struct-tree", ("-print-struct-tree", "");
   "-remove-struct-tree", ("-remove-struct-tree", "");
   "-extract-struct-tree", ("-extract-struct-tree", "");
   "-mark-as", ("-mark-as 'PDF/UA-1'", "");
   "-remove-mark", ("-remove-mark 'PDF/UA-1'", "");
   "-rasterize", ("-rasterize -gs-quiet -gs gs", "");
   "-contains-javascript", ("-contains-javascript", "");
   "-remove-javascript", ("-remove-javascript", "");
   "-revisions", ("-revisions", "");
   "-revision", ("", "-revision 1");
   "-revision2", ("", "-revision 2");
   "-revisionmax", ("", "-revision 20000");
   "-attach-files-json", ("-attach-files-json attachhello.json", "");
   "-add-page-labels-json", ("-add-page-labels-json labels.json", "");
   "-show-bboxes", ("", "-show-bboxes");
   "-show-bboxes-shape", ("", "-show-bboxes-shape '100 100 200 300'");
   "-reveal-text", ("", "-reveal-text");
   "-reveal-text-blacktext", ("", "-reveal-text AND -blacktext");
   "-test-extract-text", ("", "-test-extract-text");
   "-remove-stream-content", ("", "-remove-stream-content -no-preserve-objstm");
   "-redact-shape", ("", "-redact-shape '100 100 200 300' -progress -outline -recrypt -decrypt-force");
   "-redact-shape-no-images", ("", "-redact-shape '100 100 200 300' -redact-text leave -redact-images remove,touches -redact-inline-images remove,touches -progress -outline -recrypt -decrypt-force");
   "-redact-shape-chop-images", ("", "-redact-shape '100 100 200 300' -redact-text leave -redact-images chop,touches -redact-inline-images remove,touches -progress -outline -recrypt -decrypt-force");
   "-redact-shape-no-vectors", ("", "-redact-shape '100 100 200 300' -redact-text leave -redact-vectors remove,touches -progress -outline -recrypt -decrypt-force");
   "-redact-shape-enclosing", ("", "-redact-shape '100 100 200 300' -redact-text remove,encloses -progress -outline -recrypt -decrypt-force");
   "-redact-shape-invert", ("", "-redact-shape '100 100 200 300' -redact-invert -redact-vectors remove,touches -redact-images remove,touches -redact-inline-images remove,touches -progress -outline -recrypt -decrypt-force");
   "-redact-shape-blank", ("", "-redact-shape '100 100 200 300' -redact-vectors remove,touches -redact-images remove,touches -redact-inline-images remove,touches -redact-annotations remove,touches -redact-structure remove,containing -progress -outline -recrypt -process-images-info -decrypt-force");
   "-redact-whole-page", ("", "-redact-shape 'CMINX CMINY CW CH' -redact-vectors remove,touches -redact-images remove,touches -redact-inline-images remove,touches -redact-annotations remove,touches -outline -recrypt -decrypt-force");
   "-redact-inspect", ("", "-redact-shape '-1000000 -1000000 2000000 20000000' -redact-vectors remove,touches -redact-images remove,touches -redact-inline-images remove,touches -redact-annotations remove,touches -outline -recrypt -decrypt-force AND -decompress -no-preserve-objstm");
   "-redact-inspect-show", ("", "-decompress AND -extract-stream 'P1/Contents/[0]' -stdout");
   "-redact-apply", ("", "-redact-apply -recrypt -decrypt-force");
   "-redact-apply-type", ("", "-redact-apply-type /Square -recrypt -decrypt-force");
   "-redact", ("-redact -process-struct-trees", "1");
   "-remove-search-index", ("-remove-search-index", "");
   "-ocg-remove", ("-ocg-remove", "");
   "-remove-marked-content", ("-remove-marked-content", "");
   "-remove-acroform", ("-remove-acroform", "");
   "-flatten-annotations", ("-flatten-annotations", "");
   "-only-invisible", ("-remove-all-text -only-invisible", "");
   "-sanitize", ("-sanitize -recrypt", "");
   (* Specials, for internal testing *)
   "-dup", ("", "5DUP");
   "-page-content", ("-page-content", "1");
   "-squeeze-reprocess", ("-squeeze -squeeze-reprocess", "");
   "-mcids", ("-redact-shape '100 100 200 300' -outline -redact-structure remove,all", "");
   ]

let recrypt_allowed = function
  "-change-id" | "-remove-id" | "-copy-id-from" -> false
| _ -> true

let tests = 
  map 
   (function (x, (y, z)) ->
     let recrypt =
       if recrypt_allowed x then " -recrypt" else ""
     in
       (x, (y ^ recrypt, z)))
   tests

(* Do the test *)
let testit (s, range) todo =
  let files = dir_listing (get source) in
    let files =
      map (fun f -> (get source ^ "/") ^ f, f) (keep ispdf files)
    in
    let files = if todo < max_int then take files todo else files in
      let results =
        parallel_map
          (fun (file, leaf) ->
            if loud then
              begin
                print_newline ();
                printf "==== Testing file %s\n" file;
                flush stdout
              end;
            test !exec range s (out leaf) file)
          files
      in
          begin
            printf "\n\nResults:\n";
            print_string line;
            iter
              (fun (f, r) ->
                 print_string f;
                 print_string (implode (many ' ' (max 1 (50 - String.length f))));
                 print_string (name_of_code r);
                 print_newline ();
                 flush stdout)
              results
          end;
        let successes = length (keep (fun (_, r) -> r = 0) results) in
          printf "\n\nTests Completed: %i succeeded, %i failed.\n"
            successes (length results - successes)

let test_merge collate todo =
  let files = dir_listing (get source) in
    let files =
      map (fun f -> (get source ^ "/") ^ f, f) (keep ispdf files)
    in
      let files = if todo < max_int then take files todo else files in
        let collate = match collate with
        | 0 -> []
        | 1 -> ["-collate"]
        | n -> ["-collate-n"; string_of_int n]
        in
          let args =
            [!exec] @ collate
            @ ["-decrypt-force"; "-merge"; "-merge-add-bookmarks"; "-merge-add-bookmarks-use-titles"; "-retain-numbering"]
            @ map fst files @ ["-o"; get destination ^ "/merged.pdf"]
          in
            print_string (show_command args ^ "\n");
            flush stderr;
            ignore (command args)

(* Copy each file to temp, then merge with itself. *)
let self_merge todo =
  let files = dir_listing (get source) in
    let files =
      map (fun f -> (get source ^ "/") ^ f, f) (keep ispdf files)
    in
      let fs, fs2 = split (if todo < max_int then take files todo else files) in
        parallel_iter
          (fun (f, f2) ->
             let temp = scratch f2 "temp.pdf" in
             ignore (copy f temp);
             let args = [!exec; "-merge"; "-process-struct-trees"; "-decrypt-force"; temp; f; "-o"; get destination ^ "/" ^ f2] in
               print_string (show_command args ^ "\n");
               flush stderr;
               ignore (command args))
          (combine fs fs2)

let prepare_custom fn todo =
  let files = dir_listing (get source) in
    let files =
      map (fun f -> f, f) (keep ispdf files)
    in
      let files = if todo < max_int then take files todo else files in
      parallel_iter (fun (filename, f) -> fn filename) files

(* Here, todo is the name of the file to test splitting. *)
let test_split_inner todo =
  begin try Unix.mkdir (get destination ^ "/" ^ todo ^ ".split") 0o777 with _ -> () end;
  let args = [!exec; "-split"; get source ^ "/" ^ todo; "-chunk"; "2"; "-o"; get destination ^ "/" ^ todo ^ ".split/%%%.pdf"] in
    print_string (show_command args ^ "\n");
    flush stderr;
    ignore (command args)

let test_split =
  prepare_custom test_split_inner

let test_split_bookmarks_inner todo =
  begin try Unix.mkdir (get destination ^ "/" ^ todo ^ ".splitbookmarks") 0o777 with _ -> () end;
  let args = [!exec; "-split-bookmarks"; "0"; get source ^ "/" ^ todo; "-o"; get destination ^ "/" ^ todo ^ ".splitbookmarks/@b10@%%%.pdf"] in
    print_string (show_command args ^ "\n");
    flush stderr;
    ignore (command args)

let test_split_bookmarks =
  prepare_custom test_split_bookmarks_inner

let test_extract_all_metadata_inner todo =
  begin try Unix.mkdir (get destination ^ "/" ^ todo ^ ".extractallmetadata") 0o777 with _ -> () end;
  let args = [!exec; "-extract-all-metadata"; get source ^ "/" ^ todo; "-o"; get destination ^ "/" ^ todo ^ ".extractallmetadata"] in
    print_string (show_command args ^ "\n");
    flush stderr;
    ignore (command args)

let test_extract_all_metadata = prepare_custom test_extract_all_metadata_inner

let test_output_image_inner todo =
  begin try Unix.mkdir (get destination ^ "/" ^ todo ^ ".outputimage") 0o777 with _ -> () end;
  let args = [!exec; "-output-image"; get source ^ "/" ^ todo; "1"; "-o"; get destination ^ "/" ^ todo ^ ".outputimage%%%.png"] in
    print_string (show_command args ^ "\n");
    flush stderr;
    ignore (command args)

let test_output_image =
  prepare_custom test_output_image_inner

let get_files todo =
  let files = dir_listing (get source) in
    let files =
      map (fun f -> get source ^ "/" ^ f, f) (keep ispdf files)
    in
      if todo < max_int then take files todo else files

let test_roundtrip_bookmarks json todo =
  let add = if json then ["-add-bookmarks-json"] else ["-add-bookmarks"] in
  let lst = if json then ["-list-bookmarks-json"; "-preserve-actions"] else ["-list-bookmarks"] in
  let files = get_files todo in
    parallel_iter
      (function (filename, f) ->
         let s = scratch f in
         let bar = s "bar" and bar2 = s "bar2" and out = s "out.pdf" in
         printf "Processing file %s\n" filename;
         printf "========================================================================\n";
         flush stdout;
         (* List its bookmarks to file. *)
         ignore (command ~stdout:bar ([!exec; "-utf8"; "-gs"; "gs"; "-gs-malformed"] @ lst @ [filename]));
         (* Add those bookmarks back, copying to new pdf *)
         ignore (command ([!exec; "-utf8"; "-gs"; "gs"; "-gs-malformed"; "-recrypt"] @ add @ [bar; filename; "-o"; out]));
         ignore (copy out (get destination ^ "/" ^ f));
         (* List the new bookmarks to a file *)
         ignore (command ~stdout:bar2 ([!exec; "-utf8"; "-gs"; "gs"; "-gs-malformed"] @ lst @ [out]));
         (* Call diff on the two files *)
         ignore (command ["diff"; "-u"; bar; bar2]))
      files

(* Use the results from the jsonroundtripjson directory, and convert them to PDFs
   and write to the jsonroundtrip directory, then do it again to the second directory. *)
let test_roundtrip_json parse_content utf8 todo =
  printf "beginning of test_roundtrip_json\n";
  begin try Unix.mkdir (get destination ^ "/" ^ "jsonroundtrip") 0o777 with _ -> () end;
  begin try Unix.mkdir (get destination ^ "/" ^ "jsonroundtripjson") 0o777 with _ -> () end;
  begin try Unix.mkdir (get destination ^ "/" ^ "second") 0o777 with _ -> () end;
  let files = get_files todo in
    parallel_iter
      (function (filename, f) ->
         printf "JSON Round trip: processing file %s\n" filename;
         printf "========================================================================\n";
         flush stdout;
         (* Output the JSON. *)
         let utf8 = if utf8 then ["-utf8"] else [] in
         let parse = if parse_content then ["-output-json-parse-content-streams"] else [] in
         let cmd =
           [!exec] @ utf8 @ ["-output-json"; "-o"; get destination ^ "/jsonroundtripjson/" ^ f ^ ".json"; filename] @ parse
         in
         printf "cmd: %s\n" (show_command cmd);
         ignore (command cmd);
         (* Read back in to a PDF *)
         printf "(Reading back in...)\n%!";
         let cmd =
           [!exec; "-j"; get destination ^ "/jsonroundtripjson/" ^ f ^ ".json"; "-o"; get destination ^ "/jsonroundtrip/" ^ f]
         in
         printf "cmd: %s\n" (show_command cmd);
         ignore (command cmd);
         (* Output again... *)
         printf "(Second try...)\n%!";
         let cmd =
           [!exec] @ utf8 @ ["-output-json"; "-o"; get destination ^ "/second/" ^ f ^ ".json"; get destination ^ "/jsonroundtrip/" ^ f] @ parse
         in
         printf "cmd: %s\n" (show_command cmd);
         ignore (command cmd);
       )
      files

let test_roundtrip_annotations todo =
  begin try Unix.mkdir (results_root ^ "/" ^ "removedannotations") 0o777 with _ -> () end;
  begin try Unix.mkdir (results_root ^ "/" ^ "addedannotations") 0o777 with _ -> () end;
  let files = get_files todo in
    parallel_iter
      (function (filename, f) ->
         let bar = scratch f "bar" in
         printf "Processing file %s\n" filename;
         printf "========================================================================\n";
         flush stdout;
         (* Save annotations to bar *)
         ignore (command ~stdout:bar [!exec; "-list-annotations-json"; filename]);
         (* Remove annotations, writing to results *)
         let removed = results_root ^ "/removedannotations/" ^ f in
         ignore (command [!exec; "-remove-annotations"; filename; "-o"; removed]);
         (* Set the annotations from the JSON *)
         ignore (command [!exec; "-set-annotations"; bar; removed; "-o"; results_root ^ "/addedannotations/" ^ f])
        )
      files

let test_roundtrip_struct_tree todo =
  begin try Unix.mkdir (results_root ^ "/" ^ "replacedstructtrees") 0o777 with _ -> () end;
  let files = get_files todo in
    parallel_iter
      (function (filename, f) ->
         let json = scratch f "out.json" in
         printf "Processing file %s\n" filename;
         printf "========================================================================\n";
         flush stdout;
         (* Save structure to out.json *)
         ignore (command [!exec; "-extract-struct-tree"; filename; "-o"; json]);
         (* Set the structure tree from the JSON *)
         ignore (command [!exec; "-recrypt"; "-replace-struct-tree"; json; filename; "-o"; results_root ^ "/replacedstructtrees/" ^ f])
        )
      files

let test_update todo =
  let files = get_files todo in
    parallel_iter
      (function (filename, f) ->
         printf "Processing file %s\n" filename;
         printf "========================================================================\n";
         flush stdout;
         (* Copy to output directory *)
         let updated = results_root ^ "/update/" ^ f in
         let a = copy filename updated in
           printf "cp exit code %i\n" a;
         (* Update in place in output directory. *)
         let b = command [!exec; updated; "-rotate"; "90"; "-recrypt"; "-update"; "-o"; updated] in
           printf "cpdf exit code %i\n" b)
      files

let test_roundtrip_ocg_replace todo =
  begin try Unix.mkdir (results_root ^ "/" ^ "replaceocg") 0o777 with _ -> () end;
  parallel_iter
    (function (filename, f) ->
       printf "Processing file %s\n" filename;
       printf "========================================================================\n";
       flush stdout;
       (* Extract the ocg JSON to filename.json *)
       let json = results_root ^ "/replaceocg/" ^ f ^ ".json" in
       ignore (command ~stdout:json [!exec; "-ocg-list-json"; filename]);
       (* Run replace and output to filename.json.pdf *)
       ignore (command [!exec; "-ocg-replace"; json; filename; "-o"; json ^ ".pdf"]))
    (get_files todo)

(* Transcode all 1bpp images to CCITT G4, then G3, then G4 again. After each
   step, render every page with mutool and check the result is identical to a
   render of the original (rewritten once by cpdf, so that differences due
   only to reading and writing a malformed file are not counted). *)
let test_roundtrip_ccitt todo =
  let files = get_files todo in
    parallel_iter
      (function (filename, f) ->
         let s = scratch f in
         printf "Processing file %s\n" filename;
         printf "========================================================================\n";
         flush stdout;
         let render pdf prefix =
           ignore (command ["mutool"; "draw"; "-q"; "-r"; "40"; "-o"; s (prefix ^ "%d.pgm"); pdf])
         in
         (* Compare each base page with the corresponding page with the given
            prefix, stopping at the first difference. *)
         let check prefix =
           let bases =
             List.sort Stdlib.compare
               (List.filter
                 (fun p -> String.starts_with ~prefix:"base" p && String.ends_with ~suffix:".pgm" p)
                 (Array.to_list (Sys.readdir (Filename.dirname (s "base.pdf")))))
           in
             if bases = [] then
               begin
                 emit_err "No base pages rendered\n";
                 record_failure ("compare base*.pgm " ^ prefix ^ "*.pgm") 1
               end;
             ignore
               (List.exists
                 (fun p ->
                    let rest = String.sub p 4 (String.length p - 4) in
                      command ["cmp"; s p; s (prefix ^ rest)] <> 0)
                 bases)
         in
         ignore (command [!exec; "-decrypt-force"; filename; "-o"; s "base.pdf"]);
         render (s "base.pdf") "base";
         ignore
           (fold_left
             (fun input (method_, name) ->
                let output = s (name ^ ".pdf") in
                  ignore (command [!exec; "-decrypt-force"; "-process-images"; "-process-images-info"; "-1bpp-method"; method_; "-jbig2dec"; "jbig2dec"; "-pixel-threshold"; "0"; "-length-threshold"; "0"; input; "-o"; output]);
                  render output name;
                  check name;
                  output)
             (s "base.pdf")
             ["CCITTG4", "g4a"; "CCITT", "g3"; "CCITTG4", "g4b"]);
         ignore (copy (s "g4b.pdf") (get destination ^ "/" ^ f)))
      files

(* Linearize each file (plain, and with object streams), and check the result
   with qpdf --check-linearization. qpdf exits with 3 for warnings, which is
   how it reports most hint table problems, so these count as failures too. *)
let test_check_linearization todo =
  let files = get_files todo in
    parallel_iter
      (function (filename, f) ->
         let s = scratch f in
         printf "Processing file %s\n" filename;
         printf "========================================================================\n";
         flush stdout;
         iter
           (fun (opts, name) ->
              let output = s (name ^ ".pdf") in
                if command ([!exec; "-decrypt-force"] @ opts @ [filename; "-o"; output]) = 0 then
                  ignore (command ["qpdf"; "--check-linearization"; output]))
           [["-l"], "lin"; ["-l"; "-create-objstm"; "-no-preserve-objstm"], "linobjstm"];
         ignore (copy (s "lin.pdf") (get destination ^ "/" ^ f)))
      files

let go src dest testname number =
  set current_test testname;
  set source src;
  set destination dest;
  let todo =
    match number with
    | "all" -> max_int
    | other -> begin try int_of_string other with _ -> 0 end
  in
    match testname with
    | "-merge" -> test_merge 0 todo
    | "-collate" -> test_merge 1 todo
    | "-collate-n" -> test_merge 3 todo
    | "-split" -> test_split todo
    | "-split-bookmarks" -> test_split_bookmarks todo
    | "-roundtrip-bookmarks" -> test_roundtrip_bookmarks false todo
    | "-roundtrip-bookmarks-json" -> test_roundtrip_bookmarks true todo
    | "-roundtrip-json" -> test_roundtrip_json false false todo
    | "-roundtrip-json-utf8" -> test_roundtrip_json false true todo
    | "-roundtrip-json-parse-content" -> test_roundtrip_json true false todo
    | "-roundtrip-json-parse-content-utf8" -> test_roundtrip_json true true todo
    | "-self-merge" -> self_merge todo
    | "-roundtrip-annotations" -> test_roundtrip_annotations todo
    | "-roundtrip-struct-tree" -> test_roundtrip_struct_tree todo
    | "-update" -> test_update todo
    | "-extract-all-metadata" -> test_extract_all_metadata todo
    | "-output-image" -> test_output_image todo
    | "-ocg-replace" -> test_roundtrip_ocg_replace todo
    | "-roundtrip-ccitt" -> test_roundtrip_ccitt todo
    | "-check-linearization" -> test_check_linearization todo
    | _ ->
      match lookup testname tests with
      | Some t -> testit t todo
      | None -> failwith "unknown test"

(* The ordinary tests, which are run in parallel by "all". *)
let testnames =
  map fst tests

(* The special tests, handled individually in [go]. They are run only by
   -full. *)
let specialnames =
  ["-merge"; "-collate"; "-collate-n"; "-split"; "-split-bookmarks";
   "-roundtrip-bookmarks"; "-roundtrip-bookmarks-json"; "-roundtrip-json";
   "-roundtrip-json-utf8"; "-roundtrip-json-parse-content";
   "-roundtrip-json-parse-content-utf8"; "-self-merge"; "-roundtrip-annotations";
   "-roundtrip-struct-tree"; "-update"; "-extract-all-metadata"; "-output-image";
   "-ocg-replace"; "-roundtrip-ccitt"; "-check-linearization"]

let ordinarytest name number =
  let dir = results_root ^ "/" ^ foldername name in
    (try Unix.mkdir dir 0o777 with _ -> ());
    go "PDFTests" dir name number

let singletest name number =
  let dir = results_root ^ "/" ^ foldername name in
    (try Unix.mkdir dir 0o777 with _ -> ());
    go (get source) dir name number

let alltests number =
  parallel_iter (fun t -> ordinarytest t number) testnames

(* Ordinary and special tests, all in parallel. The special tests come last in
   the output, but are started first, since some of them are long. *)
let fulltests number =
  parallel_iter
    ~first:(fun (special, _) -> special)
    (fun (special, t) -> if special then singletest t number else ordinarytest t number)
    (map (fun t -> (false, t)) testnames @ map (fun t -> (true, t)) specialnames)

let _ =
  mkdir_p results_root;
  begin match Sys.argv with
  | [|_; "-full"; n|] -> fulltests n
  | [|_; "-cpdf"; cpdfname; "-full"; n|] ->
      exec := cpdfname; fulltests n
  | [|_; n|] -> alltests n
  | [|_; "-cpdf"; cpdfname; n|] ->
      exec := cpdfname; alltests n
  | [|_; testname; number|] ->
      singletest testname number
  | [|_; "-cpdf"; cpdfname; testname; number|] ->
      exec := cpdfname;
      singletest testname number
  | _ ->
     print_string "Syntax:\n\
     cpdftest [-cpdf exe] <number or \"all\">        (all ordinary tests)\n\
     cpdftest [-cpdf exe] -full <number or \"all\">  (ordinary and special tests)\n\
     cpdftest [-cpdf exe] testname <number or \"all\"> (single test)\n\
     Exits with code 1 if any command failed.\n";
     print_string "Available tests are:\n";
     iter (fun (t, _) -> print_string t; print_newline ()) tests;
     print_string "Special tests are:\n";
     iter (fun t -> print_string t; print_newline ()) specialnames;
     exit 2
  end;
  print_failure_summary ();
  if !failures <> [] then exit 1
