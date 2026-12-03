(* Regression tester on top of cpdftest. Run from the regression directory.

   1. Clear the results, run the old executable, and copy the results to the
      old results directory. The log goes to ../oldfoo.
   2. (Control, only with -control) Clear the results and run the old
      executable again, recording which result files differ between two runs
      of the same executable. These are nondeterministic (e.g. random IDs,
      encryption salts) and differences in them are reported separately, not
      counted as regressions.
   3. Clear the results and run the new executable. The log goes to ../newfoo.
   4. Write the log diff and the list of differing result files to foo.diff.
      Tests for which the old executable said "unknown option" are new
      features, not regressions, so they are left out of the log diff, and
      their result files appearing only in the new results are ignored.

   Both executables are run via the same symlink, exe/cpdf, so that command
   lines in the two logs are identical.

   Exit code: 0 = no differences, 1 = differences found, 2 = error. *)

let quiet = ref false
let control = ref false

let log s = if not !quiet then Printf.printf "%s\n%!" s

let q = Filename.quote

(* Run a shell command, failing unless its exit code is in [ok]. *)
let run ?(ok = [0]) s =
  log s;
  let n = Sys.command s in
    if List.mem n ok then n else
      failwith (Printf.sprintf "command exited with code %i: %s" n s)

let dest =
  match Sys.getenv_opt "CPDFTEST_DEST" with Some x when x <> "" -> x | _ -> "PDFResults"

let location p = if Filename.is_relative p then Filename.concat ".." p else p

let results = location dest

let oldresults =
  let d = Filename.dirname dest and b = Filename.basename dest in
    location (if d = Filename.current_dir_name then "Old" ^ b else Filename.concat d ("Old" ^ b))

(* Symlink through which both executables are run. Relative to the top level
   directory, where cpdftest runs. Must not contain spaces, since cpdftest
   does not quote the executable name. *)
let link_dir = "exe"
let link = Filename.concat link_dir "cpdf"
let link_from_top = Filename.concat "regression" link

let is_executable p =
  (try Unix.access p [Unix.X_OK]; true with Unix.Unix_error _ -> false)
  && not (Sys.is_directory p)

let absolute p = if Filename.is_relative p then Filename.concat (Sys.getcwd ()) p else p

(* Find the absolute path of an executable, as the shell would. *)
let resolve exe =
  if String.contains exe '/' then
    if is_executable exe then absolute exe else failwith ("not an executable: " ^ exe)
  else
    let path = String.split_on_char ':' (Option.value ~default:"" (Sys.getenv_opt "PATH")) in
      match
        List.find_map
          (fun d ->
             let p = Filename.concat (if d = "" then "." else d) exe in
               if is_executable p then Some (absolute p) else None)
          path
      with
      | Some p -> p
      | None -> failwith ("executable not found in PATH: " ^ exe)

let set_link target =
  (try Unix.mkdir link_dir 0o755 with Unix.Unix_error (Unix.EEXIST, _, _) -> ());
  (try Sys.remove link with Sys_error _ -> ());
  log (Printf.sprintf "%s -> %s" link target);
  Unix.symlink target link

let remove_contents ?(keep = []) dir =
  Array.iter
    (fun f -> if not (List.mem f keep) then ignore (run ("rm -rf " ^ q (Filename.concat dir f))))
    (Sys.readdir dir)

(* Clear results, keeping README.md which ../clean puts there. *)
let clear_results () =
  ignore (run ("mkdir -p " ^ q results));
  remove_contents ~keep:["README.md"] results

(* Run cpdftest with the given executable. cpdftest exits with 1 if any
   command failed, which is expected and is caught by the comparison. *)
let cpdftest exe args logfile =
  set_link exe;
  ignore
    (run ~ok:[0; 1]
       ("cd .. && ./cpdftest -cpdf " ^ q link_from_top ^ " " ^ args ^ " >" ^ q logfile ^ " 2>&1"))

(* All files (and directories, with a trailing /) under [root], relative to it. *)
let rec entries root rel acc =
  Array.fold_left
    (fun acc name ->
       let r = if rel = "" then name else Filename.concat rel name in
         if Sys.is_directory (Filename.concat root r)
           then entries root r ((r ^ "/") :: acc)
           else r :: acc)
    acc
    (Sys.readdir (if rel = "" then root else Filename.concat root rel))

let entries root = List.sort compare (entries root "" [])

let same_contents a b =
  let size f = (Unix.LargeFile.stat f).Unix.LargeFile.st_size in
    size a = size b
    && In_channel.with_open_bin a (fun ia ->
         In_channel.with_open_bin b (fun ib ->
           let ba = Bytes.create 65536 and bb = Bytes.create 65536 in
           let rec loop remaining =
             remaining = 0L ||
               let n = Int64.to_int (min remaining 65536L) in
                 In_channel.really_input ia ba 0 n = Some ()
                 && In_channel.really_input ib bb 0 n = Some ()
                 && Bytes.sub ba 0 n = Bytes.sub bb 0 n
                 && loop (Int64.sub remaining (Int64.of_int n))
           in
             loop (size a)))

type comparison =
  {only_old : string list;
   only_new : string list;
   differ : string list}

module S = Set.Make (String)

let compare_trees a b =
  let ea = entries a and eb = entries b in
  let sa = S.of_list ea and sb = S.of_list eb in
  let only_old = List.filter (fun e -> not (S.mem e sb)) ea in
  let only_new = List.filter (fun e -> not (S.mem e sa)) eb in
  let differ =
    List.filter
      (fun e ->
         S.mem e sb
         && e.[String.length e - 1] <> '/'
         && not (same_contents (Filename.concat a e) (Filename.concat b e)))
      ea
  in
    {only_old; only_new; differ}

let all_entries c = c.only_old @ c.only_new @ c.differ

(* Tests for which the old executable said "unknown option" are new features,
   not regressions. We split each log into per-test blocks, pair them up, and
   drop the pairs where the old block contains "unknown option". *)
let block_start = "==== Testing file"

let split_blocks lines =
  let rec go cur acc = function
    | [] -> List.rev (List.rev cur :: acc)
    | l :: t when String.starts_with ~prefix:block_start l && cur <> [] ->
        go [l] (List.rev cur :: acc) t
    | l :: t -> go (l :: cur) acc t
  in
    go [] [] lines

let contains s sub =
  let n = String.length s and m = String.length sub in
  let rec f i = i + m <= n && (String.sub s i m = sub || f (i + 1)) in
    f 0

let is_unknown_option block = List.exists (fun l -> contains l "unknown option") block

(* The result file of a block, relative to the results directory, from
   'TEST ... post="<dest>/<file>"' *)
let post_file block =
  let prefix = "post=\"" ^ dest ^ "/" in
    List.find_map
      (fun l ->
         if not (String.starts_with ~prefix:"TEST " l) then None else
           let n = String.length l and m = String.length prefix in
           let rec find i =
             if i + m > n then None
             else if String.sub l i m = prefix then
               match String.index_from_opt l (i + m) '"' with
               | Some j -> Some (String.sub l (i + m) (j - i - m))
               | None -> None
             else find (i + 1)
           in
             find 0)
      block

(* A result file and all its ancestor directories, as entries would list them *)
let with_ancestors f =
  let rec ancestors d acc =
    if d = Filename.current_dir_name || d = "/" || d = "" then acc
    else ancestors (Filename.dirname d) ((d ^ "/") :: acc)
  in
    f :: ancestors (Filename.dirname f) []

let read_lines f = In_channel.with_open_text f In_channel.input_lines

let write_lines f ls =
  Out_channel.with_open_text f (fun oc -> List.iter (fun l -> output_string oc l; output_char oc '\n') ls)

(* Write filtered logs, returning the skipped old blocks and the result entries
   they would have produced. If the logs don't pair up, filter nothing. *)
let filter_logs oldlog newlog oldout newout =
  let ob = split_blocks (read_lines oldlog) and nb = split_blocks (read_lines newlog) in
    if List.length ob <> List.length nb then
      begin
        Printf.eprintf "cpdfr: warning: logs have different numbers of tests, not ignoring unknown options\n%!";
        write_lines oldout (List.concat ob);
        write_lines newout (List.concat nb);
        [], S.empty
      end
    else
      let pairs = List.combine ob nb in
      let skipped, kept = List.partition (fun (o, _) -> is_unknown_option o) pairs in
        write_lines oldout (List.concat_map fst kept);
        write_lines newout (List.concat_map snd kept);
        List.map fst skipped,
        S.of_list
          (List.concat_map (fun (o, _) -> Option.fold ~none:[] ~some:with_ancestors (post_file o)) skipped)

let test newexe oldexe op n =
  let newexe = resolve newexe and oldexe = resolve oldexe in
  let args = (if op = "" then "-full" else q op) ^ " " ^ q n in
  (* 1. Old executable *)
  clear_results ();
  cpdftest oldexe args "oldfoo";
  ignore (run ("mkdir -p " ^ q oldresults));
  remove_contents oldresults;
  ignore (run ("cp -RH " ^ q (results ^ "/.") ^ " " ^ q (oldresults ^ "/")));
  (* 2. Control run of the old executable, to find nondeterministic outputs *)
  let unstable, unstable_log =
    if not !control then S.empty, false else
      begin
        clear_results ();
        cpdftest oldexe args "controlfoo";
        S.of_list (all_entries (compare_trees oldresults results)),
        run ~ok:[0; 1] "diff -q ../oldfoo ../controlfoo >/dev/null" = 1
      end
  in
  (* 3. New executable *)
  clear_results ();
  cpdftest newexe args "newfoo";
  (* 4. Compare *)
  let skipped, new_feature_files =
    filter_logs "../oldfoo" "../newfoo" "../oldfoo.filtered" "../newfoo.filtered"
  in
  let log_differs =
    run ~ok:[0; 1] "diff -ua ../oldfoo.filtered ../newfoo.filtered >foo.diff" = 1
  in
  let c = compare_trees oldresults results in
  (* Files only produced by the new executable for new-feature tests *)
  let _, only_new_rest =
    List.partition (fun e -> S.mem e new_feature_files) c.only_new
  in
  let c = {c with only_new = only_new_rest} in
  let stable, unstable_differ =
    List.partition (fun e -> not (S.mem e unstable)) (all_entries c)
  in
  let stable = S.of_list stable in
  let real l = List.filter (fun e -> S.mem e stable) l in
  let only_old = real c.only_old and only_new = real c.only_new and differ = real c.differ in
    Out_channel.with_open_gen [Open_append; Open_creat; Open_text] 0o644 "foo.diff"
      (fun oc ->
         let section title l =
           if l <> [] then
             begin
               Printf.fprintf oc "\n==== %s (%i)\n" title (List.length l);
               List.iter (Printf.fprintf oc "%s\n") l
             end
         in
           section ("Only in " ^ oldresults) only_old;
           section ("Only in " ^ results) only_new;
           section "Files differ" differ;
           section
             "Files differ, but also differ between two runs of the old executable, so ignored"
             unstable_differ);
    let regressions = log_differs || only_old <> [] || only_new <> [] || differ <> [] in
      Printf.printf "\nSUMMARY (details in foo.diff)\n";
      Printf.printf "Log: %s\n" (if log_differs then "DIFFERS" else "same");
      if unstable_log then
        Printf.printf
          "  (warning: log also differs between two runs of the old executable: diff ../oldfoo ../controlfoo)\n";
      Printf.printf "Only in old results: %i\n" (List.length only_old);
      Printf.printf "Only in new results: %i\n" (List.length only_new);
      Printf.printf "Differing files: %i\n" (List.length differ);
      Printf.printf "New-feature tests (old executable: unknown option, ignored): %i\n"
        (List.length skipped);
      if !control then
        Printf.printf "Differing but nondeterministic files (ignored): %i\n" (List.length unstable_differ)
      else
        Printf.printf "(No control run, so nondeterministic files are not filtered out; use -control)\n";
      Printf.printf "%s\n%!" (if regressions then "DIFFERENCES FOUND" else "No differences.");
      exit (if regressions then 1 else 0)

let usage () =
  List.iter print_endline
    ["Syntax:";
     "cpdfr [-q] [-control] newexe oldexe test number";
     "cpdfr [-q] [-control] oldexe test number   (newexe defaults to 'cpdf')";
     "";
     "test is a cpdftest test name, or '' for all tests, including the special ones.";
     "number is a number of files, or 'all'.";
     "  -q           Don't print the commands being run";
     "  -control     Do a second run of the old executable to find";
     "               nondeterministic outputs, and ignore differences in them";
     "               (slower, but fewer false positives)";
     "";
     "Exit code: 0 = no differences, 1 = differences found, 2 = error."];
  exit 2

let _ =
  let rec flags = function
    | "-q" :: t -> quiet := true; flags t
    | "-control" :: t -> control := true; flags t
    | l -> l
  in
    try
      match flags (List.tl (Array.to_list Sys.argv)) with
      | [newexe; oldexe; op; n] -> test newexe oldexe op n
      | [oldexe; op; n] -> test "cpdf" oldexe op n
      | _ -> usage ()
    with
      Failure s | Sys_error s -> Printf.eprintf "cpdfr: %s\n" s; exit 2
    | Unix.Unix_error (e, f, a) ->
        Printf.eprintf "cpdfr: %s: %s %s\n" f (Unix.error_message e) a; exit 2
