// ---------------------------------------------------------------------------
// Combinatorics.m -- graphs
// (Oscar: src/Serialization/Combinatorics.jl)
//
// ---------------------------------------------------------------------------

import "Core.m": HRF, register_serialization_type, begin_dict_node, end_dict_node,
                 begin_array_node, end_array_node, save_data_basic, SaveJsonValue,
                 load_node, end_load_node, load_array_node, LoadNodeValue, haskey, ParseInteger;

// Write the polymake object for an adjacency list (0-based node numbers)
procedure SavePolymakeGraph(s, adjl, kind)
  ns := AssociativeArray();
  ns["polymake"] := ["https://polymake.org", "4.0"];
  begin_dict_node(s);
  SaveJsonValue(s, ns : key := "_ns");
  save_data_basic(s, "common::GraphAdjacency<" cat kind cat ">" : key := "_type");
  begin_array_node(s : key := "data");
  for nb in adjl do
    SaveJsonValue(s, nb);      // JSON numbers, as polymake writes them
  end for;
  end_array_node(s);
  end_dict_node(s);
end procedure;

// The adjacency list (0-based, a List of integer sequences) of the polymake
// object under the cursor (or of its bare "data" array)
function LoadAdjacencyList(s)
  entered := haskey(s, "data");
  if entered then
    load_node(s, "data");
  end if;
  adjl := [* *];
  for i in [1..load_array_node(s)] do
    nb := LoadNodeValue(s, i);
    if Type(nb) eq JsonNull then
      Append(~adjl, [Integers() | ]);
    else
      Append(~adjl, [Integers() | ParseInteger(j) : j in nb]);
    end if;
  end for;
  if entered then
    end_load_node(s);
  end if;
  return adjl;
end function;

procedure save_object_GraphUndirected(s, G)
  V := VertexSet(G);
  adjl := [* *];
  for i in [1..#V] do
    Append(~adjl, Sort([Integers() | Index(u) - 1 : u in Neighbours(V ! i)]));
  end for;
  SavePolymakeGraph(s, adjl, "Undirected");
end procedure;

function load_object_GraphUndirected(s, p)
  adjl := LoadAdjacencyList(s);
  n := #adjl;
  E := {};
  for i in [1..n] do
    for j in adjl[i] do
      if i lt j + 1 then
        Include(~E, {i, j + 1});
      end if;
    end for;
  end for;
  if #E eq 0 then
    return EmptyGraph(n);
  end if;
  G := Graph< n | E >;
  return G;
end function;

procedure save_object_GraphDirected(s, G)
  V := VertexSet(G);
  adjl := [* *];
  for i in [1..#V] do
    Append(~adjl, Sort([Integers() | Index(u) - 1 : u in OutNeighbours(V ! i)]));
  end for;
  SavePolymakeGraph(s, adjl, "Directed");
end procedure;

function load_object_GraphDirected(s, p)
  adjl := LoadAdjacencyList(s);
  n := #adjl;
  E := {};
  for i in [1..n] do
    for j in adjl[i] do
      Include(~E, [i, j + 1]);
    end for;
  end for;
  if #E eq 0 then
    return EmptyDigraph(n);
  end if;
  G := Digraph< n | E >;
  return G;
end function;

// Called once from Init.m 
procedure RegisterCombinatoricsTypes()
  register_serialization_type(rec< HRF | key := "Graph{Undirected}", name := "Graph{Undirected}", cats := [GrphUnd],
    uses_id := false, singleton := false, save_object := save_object_GraphUndirected, load_object := load_object_GraphUndirected >);
  register_serialization_type(rec< HRF | key := "Graph{Directed}", name := "Graph{Directed}", cats := [GrphDir],
    uses_id := false, singleton := false, save_object := save_object_GraphDirected, load_object := load_object_GraphDirected >);
end procedure;
