open Graph

(*finding the augmented path for the graph : a path from 
the source to the sink through which additional flow can be sent

We have used BFS here and this implementation is called Edmonds-Karp Algorithm
*)

let rec dfs gr visited s t = 
  if s = t then Some []
  else
    let visited = s :: visited in  (*on marque s comme visite*)
    let rec essaie arcs = match arcs with 
    |[] -> None (* plus aucun arc a essayer *)
    |arc::res -> 
        if (arc.lbl > 0  && not (List.mem arc.tgt visited)) then 
        (match (dfs gr visited arc.tgt t) with (*on passe au voisin*)
        |Some chemin -> Some (arc :: chemin)
        |None -> essaie res) (*pas de chemin trouvé : arc suivant*)
        else essaie res (*arc saturé ou deja visité*)
    in
    essaie (out_arcs gr s)


      

