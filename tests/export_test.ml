open Graph
open Tools

let () =
  (* A small graph with an isolated node. *)
  let graph = List.fold_left new_node empty_graph [0; 1; 2] in
  let graph = new_arc graph {src = 0; tgt = 1; lbl = 5} in

  let mapped = gmap graph string_of_int in
  (* export: write the existing mapped graph and check its contents. *)
  let path = Filename.temp_file "export_test_" ".dot" in
  Gfile.export path mapped;

  let file = open_in path in
  let rec read_lines () =
    match input_line file with
    | line -> String.trim line :: read_lines ()
    | exception End_of_file -> []
  in
  let lines = read_lines () in
  close_in file;
  Sys.remove path;

  List.iter (fun expected -> assert (List.mem expected lines))
    ["0;"; "1;"; "2;"; "0 -> 1 [label = \"5\"];"; "}"];

  print_endline "All export checks passed!"
