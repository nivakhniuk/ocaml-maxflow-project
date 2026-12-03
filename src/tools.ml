(* Yes, we have to repeat open Graph. *)
open Graph

(* assert false is of type ∀α.α, so the type-checker is happy. *)
let clone_nodes (gr:'a graph) = n_fold gr new_node empty_graph ;;

(*f changes lbl of arc*)
let gmap (gr:'a graph) f =
  e_fold gr (fun graph arc ->
    new_arc graph {arc with lbl = (f arc.lbl)}) (clone_nodes gr);;


let add_arc gr id1 id2 n =
  match (find_arc gr id1 id2) with
    | None -> new_arc gr {src=id1; tgt=id2; lbl=n;}
    | Some arc -> new_arc gr {arc with lbl = arc.lbl + n};;


(* Replace _gr and _f by gr and f when you start writing the real function. *)

(*transformer arc list en string list*)

(*concatener les String list pour tester dfs*)


