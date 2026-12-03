(* Regression tester on top of cpdftest *)
open Pdfutil

let debug = ref true

let command s =
  if !debug then Printf.printf "%s\n%!" s;
  match Sys.command s with
  | 0 | 1 -> () (* Sadly, diff exit code 1 means "differences" not errors *)
  | n -> failwith ("command exited with code " ^ string_of_int n)

let dest =
  match Sys.getenv_opt "CPDFTEST_DEST" with Some x when x <> "" -> x | _ -> "PDFResults"

let location p = if Filename.is_relative p then Filename.concat ".." p else p

let results = location dest

let oldresults =
  let d = Filename.dirname dest and b = Filename.basename dest in
    location (if d = Filename.current_dir_name then "Old" ^ b else Filename.concat d ("Old" ^ b))

(* 1. call ../cpdftest -cpdf oldexe -command >oldfoo
   2. copy results to old results
   3. call ../cpdftest -cpdf newexe -command >newfoo
   4. diff oldfoo and newfoo to foo
   5. diff results and old results *)
let test newexe oldexe op n =
  command ("cd ..; ./cpdftest -cpdf " ^ oldexe ^ " " ^ op ^ " " ^ n ^ " >oldfoo 2>&1");
  let q = Filename.quote in
  command ("mkdir -p " ^ q oldresults);
  command ("rm -rf " ^ q oldresults ^ "/* " ^ q oldresults ^ "/.[!.]*");
  command ("cp -RH " ^ q (results ^ "/.") ^ " " ^ q (oldresults ^ "/"));
  command ("cd ..; ./cpdftest -cpdf " ^ newexe ^ " " ^ op ^ " " ^ n ^ " >newfoo 2>&1");
  command ("diff -ua ../oldfoo ../newfoo >foo.diff");
  command ("diff -r --brief " ^ q oldresults ^ " " ^ q results ^ " >>foo.diff")

let _ =
  match Sys.argv with
  | [|_; newexe; oldexe; op; n|] ->
      test newexe oldexe op n
  | [|_; oldexe; op; n|] ->
      test "cpdf" oldexe op n
  | _ ->
     print_string "Syntax:\n\
     cpdfr newexe oldexe command\n\
     cpdfr oldexe command (default newexe is 'cpdf')\n";
     exit 2
