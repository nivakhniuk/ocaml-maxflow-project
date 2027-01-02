open Graph

(*
    This package implements augmented path search via DFS
    and integrates it inside FordFulkerson function that returns maxflow
*)



(* FordFulkerson : graph -> source -> sink -> maxflow *)
val fordFulkerson: int graph -> id -> id -> int

(* Returns the maximum flow and the final residual graph. *)
val fordFulkerson_with_residual : int graph -> id -> id -> int * int graph
