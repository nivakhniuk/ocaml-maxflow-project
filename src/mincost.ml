open Graph

(* finding the augmented path for the graph : a path from
the source to the sink through which additional flow can be sent *)
type flow_label = {
  capacity : int;
  cost : int;
}

type route = {
  distance : int;
  predecessor : flow_label arc option;
}


(* !!! ALL THAT IS List.assoc IS LITERALLY A DICTIONARY : (KEY : VALUE). *)
let set_route node_id route routes =
  (node_id, route) :: List.remove_assoc node_id routes
  
let find_cheapest_path graph idsource idtarget =
    (* We start at the source, so reaching it costs 0.
       We haven't used any arc to get there. *)
    let initial_routes =
      [(idsource, { distance = 0; predecessor = None })]
    in

    (* Check if going through this arc gives us a cheaper way
       to reach its destination. *)
    let relax (routes, changed) arc =
        (* We can only use arcs that still have capacity left. *)
        if arc.lbl.capacity <= 0 then
            (routes, changed)
        else
            match List.assoc_opt arc.src routes with
            | None ->
                (* We haven't found a way to reach the start of this arc yet. *)
                (routes, changed)
            | Some source_route ->
                (* Add the cost of this arc to the cost of getting to its start.
                   A reverse arc can have a negative cost. *)
                let candidate = source_route.distance + arc.lbl.cost in
                let better_route = { distance = candidate; predecessor = Some arc } in

                match List.assoc_opt arc.tgt routes with
                | None ->
                    (* This is the first time we've reached this destination. *)
                    (set_route arc.tgt better_route routes, true)
                | Some current ->
                    (* We already know a route. Replace it only if the new one
                       is cheaper. We save the last arc so we can retrace it later. *)
                    if candidate < current.distance then
                        (set_route arc.tgt better_route routes, true)
                    else
                        (* An earlier arc may have improved another route,
                           so we keep the value of changed. *)
                        (routes, changed)
    in

    (* remaining is the number of full scans we can still do. *)
    let rec scan remaining routes =
        if remaining <= 0 then
            routes
        else
            (* Start each scan with the routes we already know and reset
               changed to false. Each arc sees the updates from earlier arcs. *)
            let updated_routes, changed = e_fold graph relax (routes, false) in

            (* If a route changed, an arc we checked earlier might now
               lead to a cheaper route. Otherwise, we can stop early. *)
            if changed then scan (remaining - 1) updated_routes
            else updated_routes
    in

    let node_count = n_fold graph (fun count _ -> count + 1) 0 in

    (* A path that visits each node once has at most node_count - 1 arcs.
       In the worst case, we need one scan for each arc along that path. *)
    let routes = scan (node_count - 1) initial_routes in

    (* Start at the target and follow the saved arcs back to the source. *)
    let rec build_path node path =
        if node = idsource then
            Some path
        else
            match List.assoc_opt node routes with
            | Some { predecessor = Some arc; _ } ->
                (* We found the last arc first. By adding each arc to the
                   front of the list, we get the path in source-to-target order. *)
                build_path arc.src (arc :: path)
            | _ ->
                (* We can't trace a path back to the source. *)
                None
    in
    build_path idtarget []


let compute_bottleneck path = (* finds minimal capacity edge of a path *)
    let rec loop path bottleneck =
        match path with
        | [] -> bottleneck
        | arc::res ->
            if arc.lbl.capacity < bottleneck then
                loop res arc.lbl.capacity
            else
                loop res bottleneck
    in
    loop path max_int


let rec update_residual graph path bottleneck =
    match path with
    | [] -> graph
    | arc :: remaining_path ->
        (* Forward arc: remaining capacity decreases by the bottleneck *)
        let graph_after_forward =
            new_arc graph { arc with lbl = {capacity = arc.lbl.capacity - bottleneck; cost = arc.lbl.cost} } in
        (* Backward arc: cancellable flow increases by the bottleneck *)
        begin
        match find_arc graph_after_forward arc.tgt arc.src with
        (* already exists: add the bottleneck to its label *)
        | Some reverse_arc ->
            update_residual
                (new_arc graph_after_forward { reverse_arc with lbl = {capacity = reverse_arc.lbl.capacity + bottleneck; cost = -arc.lbl.cost}; })
                remaining_path bottleneck
        (* doesn't exist yet: create it with the bottleneck as label *)
        | None ->
            update_residual
                (new_arc graph_after_forward { src = arc.tgt; tgt = arc.src; lbl = { capacity = bottleneck; cost = -arc.lbl.cost }; })
                remaining_path bottleneck
        end


let min_cost_max_flow graph idsource idsink =
    let rec loop graph totalflow totalcost =
        match find_cheapest_path graph idsource idsink with
        | None | Some [] -> (totalflow, totalcost, graph) 
        | Some path -> 
            let bottleneck = compute_bottleneck path in
            let cost_per_one_capacity = List.fold_left (fun sum arc -> sum + arc.lbl.cost) 0 path in
            loop (update_residual graph path bottleneck) (totalflow + bottleneck) (totalcost+(bottleneck*cost_per_one_capacity))
    in
    loop graph 0 0
