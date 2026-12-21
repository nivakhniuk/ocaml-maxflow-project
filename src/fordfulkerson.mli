open Graph
(*open Tools*)

(*
    This package implements augmented path search via DFS
    and intergrates it inside FordFulkerson function that returns maxflow
*)



(* FordFulkerson : graph -> source -> sink -> maxflow *)
val fordFulkerson: int graph -> id -> id -> int
