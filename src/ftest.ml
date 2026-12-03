open Tools
open Gfile
    
let () =

  (* Check the number of command-line arguments *)
  if Array.length Sys.argv <> 5 then
    begin
      Printf.printf
        "\n ✻  Usage: %s infile source sink outfile\n\n%s%!" Sys.argv.(0)
        ("    🟄  infile  : input file containing a graph\n" ^
         "    🟄  source  : identifier of the source vertex (used by the ford-fulkerson algorithm)\n" ^
         "    🟄  sink    : identifier of the sink vertex (ditto)\n" ^
         "    🟄  outfile : output file in which the result should be written.\n\n") ;
      exit 0
    end ;


  (* Arguments are : infile(1) source-id(2) sink-id(3) outfile(4) *)
  
  let infile = Sys.argv.(1)
  and outfile = Sys.argv.(4)
  
  (* These command-line arguments are not used for the moment. *)
  and source = int_of_string Sys.argv.(2)
  and sink = int_of_string Sys.argv.(3)
  in

  (* Read the input graph. *)
  let graph = from_file infile in

  (* Copy its nodes into a graph with no arcs. *)
  let cloned_graph = clone_nodes graph in

  (* Write the cloned graph. *)
  write_file outfile cloned_graph ;

  (* Test of dfs: look for a path from source to sink.
     dfs needs an int graph, but from_file gives a string graph : we convert it to with gmap. *)
  let int_graph = gmap graph int_of_string in
  match Fordfulkerson.dfs int_graph [] source sink with
  | None -> Printf.printf "Pas de chemin de %d a %d\n" source sink
  | Some chemin ->
    Printf.printf "Chemin trouve de %d a %d :\n" source sink ;
    List.iter (fun arc -> Printf.printf "  %d -> %d (capacite %d)\n" arc.Graph.src arc.Graph.tgt arc.Graph.lbl) chemin

  
