open Graph
open Tools

let () =
  (* A small graph with an isolated node. *)
  let graph = List.fold_left new_node empty_graph [0; 1; 2] in
  let graph = new_arc graph {src = 0; tgt = 1; lbl = 5} in

  (* clone_nodes: preserve nodes, remove arcs. *)
  let cloned = clone_nodes graph in
  n_iter graph (fun id ->
    assert (node_exists cloned id);
    assert (out_arcs cloned id = []));

  (* gmap: preserve nodes and endpoints, and allow a new label type. *)
  let mapped = gmap graph string_of_int in
  n_iter graph (fun id -> assert (node_exists mapped id));
  assert (find_arc mapped 0 1 = Some {src = 0; tgt = 1; lbl = "5"});
  assert (out_arcs mapped 1 = [] && out_arcs mapped 2 = []);

  (* add_arc: create an arc, then increase its value. *)
  let added = add_arc cloned 0 1 5 in
  assert (find_arc added 0 1 = Some {src = 0; tgt = 1; lbl = 5});
  let updated = add_arc added 0 1 3 in
  assert (find_arc updated 0 1 = Some {src = 0; tgt = 1; lbl = 8});
  assert (find_arc added 0 1 = Some {src = 0; tgt = 1; lbl = 5});

  print_endline "All Tools checks passed!";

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