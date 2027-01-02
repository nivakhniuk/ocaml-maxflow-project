open Graph

type flow_label = {
  capacity : int;
  cost : int;
}

val min_cost_max_flow: flow_label graph -> id -> id -> (int * int * flow_label graph)