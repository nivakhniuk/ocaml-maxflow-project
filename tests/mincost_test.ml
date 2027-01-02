open Graph
open Mincost

let () =
  (* One arc from source 0 to sink 1. *)
  let graph = new_node empty_graph 0 in
  let graph = new_node graph 1 in
  let graph = new_arc graph { src = 0; tgt = 1; lbl = { capacity = 3; cost = 2 } } in

  let flow, cost, residual = min_cost_max_flow graph 0 1 in
  assert (flow = 3);
  assert (cost = 3 * 2);

  (* We can undo all 3 units, saving 2 per unit. *)
  match find_arc residual 1 0 with
  | None -> failwith "Missing reverse arc"
  | Some arc ->
      assert (arc.lbl.capacity = 3);
      assert (arc.lbl.cost = -2);;

print_endline "All mincost checks passed!";
