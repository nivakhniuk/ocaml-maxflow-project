(* File, sink, expected maximum flow from node 0 (minimum cut capacity). *)
let cases = [
  "graph1.txt", 5, 25;
  "graph2.txt", 12, 7;
  "graph3.txt", 2, 6;
  "graph4.txt", 5, 14;
  "graph5.txt", 5, 3;
  "graph6.txt", 5, 23;
  "graph7.txt", 9, 1723;
  "graph8.txt", 5, 7;
  "graph9.txt", 3, 6;
  "graph10.txt", 7, 31;
]

let () =
  List.iter (fun (file, sink, expected) ->
    let graph = Gfile.from_file (Filename.concat "../graphs" file) in
    let capacities = Tools.gmap graph int_of_string in
    let actual = Fordfulkerson.fordFulkerson capacities 0 sink in
    if actual <> expected then
      Printf.eprintf "%s: expected %d, got %d\n%!" file expected actual;
    assert (actual = expected);
    Printf.printf "%s passed (max flow = %d)\n%!" file actual
  ) cases
