// ---------------------------------------------------------------------------
// Containers.m -- Vector, Tuple, Set, Dict, Matrix, MultiDimArray, NamedTuple
//
//   Magma SeqEnum  <-> Oscar Vector   (homogeneous list)
//   Magma List/Tup <-> Oscar Tuple    (inhomogeneous list; loaded as List)
//   Magma SetEnum  <-> Oscar Set
//   Magma Assoc    <-> Oscar Dict
//   Oscar Matrix (a Julia matrix) is loaded as a Magma matrix if the entries
//   are ring elements; MultiDimArray as nested sequences; NamedTuple as an
//   associative array (load only).
// ---------------------------------------------------------------------------

import "Core.m": HRF, LTRF, TPNone, TPObj, TPTp, TPList, TPDict, register_serialization_type,
                 HandlerFor, HandlerByKey, TryDecodeType, type_and_params, TPEqual,
                 begin_dict_node, end_dict_node, begin_array_node, end_array_node, SaveEntry,
                 load_node, end_load_node, load_array_node, LoadNodeValue, NodeValue, NodeKeys,
                 haskey, load_object, load_type_and_params, LoadParams,
                 HasParams, ParseInteger, ListToSequence, WriteMrdi, IsTypeNode;

// Type parameters for the elements of a sequence or set. For an empty
// container we use a representative of the universe.
function ContainerEntryTypeAndParams(S)
  if #S gt 0 then
    for x in S do
      return type_and_params(x);
    end for;
  end if;
  try
    U := Universe(S);
  catch e
    error "MaRDI: cannot determine the element type of an empty sequence or set without universe; create it as [U|] or {U|}";
  end try;
  if U cmpeq Parent("") then
    return TPNone("String");
  end if;
  if U cmpeq Booleans() then
    return TPNone("Bool");
  end if;
  repr := false;
  found := false;
  try
    repr := Zero(U);
    found := true;
  catch e
    found := false;
  end try;
  if not found then
    try
      repr := U ! 0;
      found := true;
    catch e
      found := false;
    end try;
  end if;
  if not found then
    error "MaRDI: cannot determine the element type of an empty sequence or set over " cat Sprint(U);
  end if;
  return type_and_params(repr);
end function;

// Empty sequence with the right universe if we know it
function EmptySequenceFor(ltp)
  p := ltp`params;
  if HasParams(p) then
    try
      return [p | ];
    catch e
      dummy := 0;
    end try;
  end if;
  k := ltp`key;
  if k eq "ZZRingElem" or k eq "Base.Int" or k eq "BigInt" then
    return [Integers() | ];
  elif k eq "QQFieldElem" then
    return [Rationals() | ];
  elif k eq "Bool" then
    return [Booleans() | ];
  elif k eq "String" or k eq "Symbol" then
    return [Parent("") | ];
  end if;
  return [];
end function;

// ---------------------------------------------------------------------------
// Vector
// ---------------------------------------------------------------------------

// Vector (Magma SeqEnum):
// Entries of uses_id types (rings, fields, ...) are written as UUIDs.
procedure save_object_Vector(s, S)
  begin_array_node(s);
  for x in S do
    SaveEntry(s, x);
  end for;
  end_array_node(s);
end procedure;

// p: the LT of the entries.  Returns a SeqEnum, or a List if Magma finds no
// common universe for the entries.
function load_object_Vector(s, p)
  n := load_array_node(s);
  if n eq 0 then
    return EmptySequenceFor(p);
  end if;
  L := [* *];
  for i in [1..n] do
    Append(~L, load_object(s, p : key := i));
  end for;
  return ListToSequence(L);
end function;

// The type of the entries is taken from the first entry or, for empty
// sequences, from the universe
function type_and_params_Vector(S)
  return TPTp("Vector", ContainerEntryTypeAndParams(S));
end function;

// ---------------------------------------------------------------------------
// Tuple
// ---------------------------------------------------------------------------

// Tuple (Magma List or Tup): one type per entry
// TP of a tuple, for the handler with key k
function TupleTypeAndParams(k, t)
  L := [* *];
  for i in [1..#t] do
    Append(~L, type_and_params(t[i]));
  end for;
  return TPList(k, L);
end function;

// Tuple (Magma List or Tup): one type per entry
// Magma tuples (Tup) are written with "_instance": "Tup", lists without.
function type_and_params_Tuple(t)
  return TupleTypeAndParams("Tuple", t);
end function;

function type_and_params_Tup(t)
  return TupleTypeAndParams("Tuple#Tup", t);
end function;

procedure save_object_Tuple(s, t)
  begin_array_node(s);
  for i in [1..#t] do
    SaveEntry(s, t[i]);
  end for;
  end_array_node(s);
end procedure;

// p: List of LTs, one per entry.  Returns a List.
function load_object_Tuple(s, p)
  L := [* *];
  if not HasParams(p) then
    return L;
  end if;
  if load_array_node(s) ne #p then
    error "MaRDI: Tuple data does not match its type parameters";
  end if;
  for i in [1..#p] do
    Append(~L, load_object(s, p[i] : key := i));
  end for;
  return L;
end function;

// ---------------------------------------------------------------------------
// Set
// ---------------------------------------------------------------------------

// Set (Magma SetEnum): like Vector, with "name": "Set"
// _instance "Tup": rebuild a Magma tuple from the loaded List
function load_object_Tup(s, p)
  L := load_object_Tuple(s, p);
  try
    t := < >;
    for x in L do
      Append(~t, x);
    end for;
    return t;
  catch e
    dummy := 0;
  end try;
  return L;
end function;

function load_object_Set(s, p)
  S := load_object_Vector(s, p);
  if Type(S) eq List then
    error "MaRDI: the entries of the set have no common universe in Magma";
  end if;
  return SequenceToSet(S);
end function;

function type_and_params_Set(S)
  return TPTp("Set", ContainerEntryTypeAndParams(S));
end function;

// Indexed sets (SetIndx) are written as Set with "_instance": "SetIndx";
// The order of the entries is kept.
function type_and_params_SetIndx(S)
  return TPTp("Set#SetIndx", ContainerEntryTypeAndParams(S));
end function;

function load_object_SetIndx(s, p)
  S := load_object_Vector(s, p);
  if Type(S) eq List then
    error "MaRDI: the entries of the set have no common universe in Magma";
  end if;
  if #S eq 0 then
    try
      return {@ Universe(S) | @};
    catch e
      return {@ @};
    end try;
  end if;
  return {@ x : x in S @};
end function;

// ---------------------------------------------------------------------------
// Dict
//
// Three encodings:
//  (a) keys String/Symbol/Int, values of one type:
//        params {key_params: "String", value_params: <type>}, data {k: v}
//  (b) keys String/Symbol/Int, values of different types (Dict{String, Any}):
//        params {key_params: "String", k1: <type1>, ...}, data {k: v}
//  (c) other keys: params {key_params: <type>, value_params: <type>},
//        data [[k, v], ...]
// ---------------------------------------------------------------------------

// "String" or "Base.Int" if the keys allow the encodings (a)/(b), "" otherwise
function DictKeyKind(A)
  ks := Keys(A);
  if forall{k : k in ks | Type(k) eq MonStgElt} then
    return "String";
  end if;
  if forall{k : k in ks | Type(k) eq RngIntElt and Abs(k) le 2^63 - 1} then
    return "Base.Int";
  end if;
  return "";
end function;

// The JSON object key for a key of kind "String" / "Base.Int"
function DictKeyString(k)
  if Type(k) eq MonStgElt then
    return k;
  end if;
  return IntegerToString(k);
end function;

// Chooses encoding (a), (b) or (c) depending on the keys and on whether all
// values have the same type
function type_and_params_Dict(A)
  ks := [k : k in Keys(A)];
  kk := DictKeyKind(A);
  vts := [* *];
  for k in ks do
    Append(~vts, type_and_params(A[k]));
  end for;
  uniform := forall{i : i in [2..#vts] | TPEqual(vts[1], vts[i])};
  if kk ne "" then
    if #ks eq 0 then
      return TPDict("Dict", [* <"key_params", "type", kk>, <"value_params", "type", "Nothing"> *]);
    end if;
    if uniform then
      return TPDict("Dict", [* <"key_params", "type", kk>, <"value_params", "tp", vts[1]> *]);
    end if;
    if WriteMrdi() then
      // per-key value types as [key, type] pairs
      P := [* *];
      for i in [1..#ks] do
        Append(~P, <DictKeyString(ks[i]), vts[i]>);
      end for;
      return TPDict("Dict", [* <"key_params", "type", kk>, <"value_params", "pairs", P> *]);
    end if;
    E := [* <"key_params", "type", kk> *];
    for i in [1..#ks] do
      Append(~E, <DictKeyString(ks[i]), "tp", vts[i]>);
    end for;
    return TPDict("Dict", E);
  end if;
  kts := [* *];
  for k in ks do
    Append(~kts, type_and_params(k));
  end for;
  if not forall{i : i in [2..#kts] | TPEqual(kts[1], kts[i])} then
    error "MaRDI: the keys of the associative array have different types";
  end if;
  if not uniform then
    error "MaRDI: the values of the associative array have different types; this is only supported for string or integer keys";
  end if;
  return TPDict("Dict", [* <"key_params", "tp", kts[1]>, <"value_params", "tp", vts[1]> *]);
end function;

// Data for the encodings (a)/(b): {key: value}; (c): [[key, value], ...]
procedure save_object_Dict(s, A)
  ks := [k : k in Keys(A)];
  kk := DictKeyKind(A);
  if kk ne "" then
    // Per-key types: values of singleton types have no data in Oscar
    begin_dict_node(s);
    for k in ks do
      v := A[k];
      h := HandlerFor(v);
      if not h`singleton then
        SaveEntry(s, v : key := DictKeyString(k));
      end if;
    end for;
    end_dict_node(s);
    return;
  end if;
  begin_array_node(s);
  for k in ks do
    begin_array_node(s);
    SaveEntry(s, k);
    SaveEntry(s, A[k]);
    end_array_node(s);
  end for;
  end_array_node(s);
end procedure;

// Cursor at the "_type" node.  Returns an Assoc with "key" (LT of the keys)
// and either "value" (LT of all values) or "per" (Assoc key -> LT of that value)
function load_type_and_params_Dict(s)
  load_node(s, "params");
  R := AssociativeArray();
  R["key"] := LoadParams(s : key := "key_params");
  vp := haskey(s, "value_params") select NodeValue(s)["value_params"] else false;
  if Type(vp) eq List then
    // per-key value types as [key, type] pairs
    per := AssociativeArray();
    n := load_array_node(s : key := "value_params");
    for i in [1..n] do
      load_node(s, i);
      per[LoadNodeValue(s, 1)] := LoadParams(s : key := 2);
      end_load_node(s);
    end for;
    end_load_node(s);
    R["per"] := per;
  elif Type(vp) eq Assoc and not IsDefined(vp, "_type") and not IsTypeNode(vp) then
    // per-key value types as a dict (Oscar 1.8.0+2)
    per := AssociativeArray();
    load_node(s, "value_params");
    for k in NodeKeys(s) do
      per[k] := LoadParams(s : key := k);
    end for;
    end_load_node(s);
    R["per"] := per;
  elif Type(vp) ne BoolElt then
    R["value"] := LoadParams(s : key := "value_params");
  else
    per := AssociativeArray();
    for k in NodeKeys(s) do
      if k ne "key_params" then
        per[k] := LoadParams(s : key := k);
      end if;
    end for;
    R["per"] := per;
  end if;
  end_load_node(s);
  return R;
end function;

// JSON object keys are strings; integer keys are converted back
function ConvertDictKey(kt, k)
  if kt`key in {"Base.Int", "Int64", "Int32", "Int16", "Int8"} then
    return ParseInteger(k);
  end if;
  return k;
end function;

// Data {key: value, ...} (encodings (a)/(b)) or [[key, value], ...] (c)
function load_object_Dict(s, p)
  A := AssociativeArray();
  kt := p["key"];
  if IsDefined(p, "value") then
    vt := p["value"];
    if Type(NodeValue(s)) eq Assoc then
      for k in NodeKeys(s) do
        A[ConvertDictKey(kt, k)] := load_object(s, vt : key := k);
      end for;
    else
      n := load_array_node(s);
      for i in [1..n] do
        load_node(s, i);
        k := load_object(s, kt : key := 1);
        A[k] := load_object(s, vt : key := 2);
        end_load_node(s);
      end for;
    end if;
    return A;
  end if;
  per := p["per"];
  for k in Keys(per) do
    vt := per[k];
    h := HandlerByKey(vt`key);
    if h`singleton then
      // no data: the loader of a singleton does not look at the cursor
      A[ConvertDictKey(kt, k)] := load_object(s, vt);
    else
      A[ConvertDictKey(kt, k)] := load_object(s, vt : key := k);
    end if;
  end for;
  return A;
end function;

// ---------------------------------------------------------------------------
// Julia Matrix and multidimensional arrays (load only)
// ---------------------------------------------------------------------------

// Julia Matrix (load only): {"_type": {"name": "Matrix", "params": <entry type>},
// "data": [[row 1], [row 2], ...]}.  A Magma matrix if the entries are ring
// elements, otherwise a sequence of rows.
function load_object_Matrix(s, p)
  rows := [* *];
  for i in [1..load_array_node(s)] do
    load_node(s, i);
    Append(~rows, load_object_Vector(s, p));
    end_load_node(s);
  end for;
  nr := #rows;
  nc := (nr gt 0) select #rows[1] else 0;
  flat := [* *];
  for r in rows do
    for x in r do
      Append(~flat, x);
    end for;
  end for;
  R := false;
  if HasParams(p`params) then
    R := p`params;
  elif p`key in {"ZZRingElem", "Base.Int", "BigInt", "Int64", "Int32"} then
    R := Integers();
  elif p`key eq "QQFieldElem" then
    R := Rationals();
  elif #flat gt 0 then
    try
      R := Parent(flat[1]);
    catch e
      R := false;
    end try;
  end if;
  if Type(R) ne BoolElt then
    try
      if nr * nc eq 0 then
        return ZeroMatrix(R, nr, nc);
      end if;
      return Matrix(R, nr, nc, [R ! flat[i] : i in [1..#flat]]);
    catch e
      dummy := 0;
    end try;
  end if;
  // Entries that are not ring elements: sequence of rows
  return [r : r in rows];
end function;

// Depth-many nested arrays -> nested sequences
function LoadNestedArray(s, p, depth)
  if depth eq 1 then
    return load_object_Vector(s, p);
  end if;
  L := [* *];
  for i in [1..load_array_node(s)] do
    load_node(s, i);
    Append(~L, LoadNestedArray(s, p, depth - 1));
    end_load_node(s);
  end for;
  return ListToSequence(L);
end function;

// MultiDimArray (Julia Array with >= 3 dimensions, load only):
//   params {"subtype_params": <entry type>, "dims": "3"}, data: nested arrays.
// Returns <LT of the entries, number of dimensions>.
function load_type_and_params_MultiDimArray(s)
  load_node(s, "params");
  sub := LoadParams(s : key := "subtype_params");
  dims := ParseInteger(LoadNodeValue(s, "dims"));
  end_load_node(s);
  return [* sub, dims *];
end function;

function load_object_MultiDimArray(s, p)
  return LoadNestedArray(s, p[1], p[2]);
end function;

// NamedTuple (load only): params {"names": [...], "tuple_params": [<type>, ...]}
// (Oscar 1.8), data [<value>, ...].  Loaded as an Assoc name -> value.
function load_type_and_params_NamedTuple(s)
  load_node(s, "params");
  if not (haskey(s, "names") and haskey(s, "tuple_params")) then
    // Oscar >= 1.8.0+2 writes {field: type, ...}: the order of the fields is
    // only given by the order of the keys of a JSON object, which the JSON
    // parser of this package does not keep
    error "MaRDI: NamedTuple with params {field: type, ...} cannot be loaded (the order of the fields is not known)";
  end if;
  names := [* *];
  for x in LoadNodeValue(s, "names") do
    Append(~names, x);
  end for;
  types := [* *];
  n := load_array_node(s : key := "tuple_params");
  for i in [1..n] do
    load_node(s, i);
    Append(~types, LoadParams(s));
    end_load_node(s);
  end for;
  end_load_node(s);    // tuple_params
  end_load_node(s);    // params
  return [* names, types *];
end function;

function load_object_NamedTuple(s, p)
  A := AssociativeArray();
  for i in [1..#p[1]] do
    A[p[1][i]] := load_object(s, p[2][i] : key := i);
  end for;
  return A;
end function;

// Called once from Init.m 
procedure RegisterContainerTypes()
  register_serialization_type(rec< HRF | key := "Vector", name := "Vector", cats := [SeqEnum],
    uses_id := false, singleton := false,
    type_and_params := type_and_params_Vector, save_object := save_object_Vector, load_object := load_object_Vector >);
  register_serialization_type(rec< HRF | key := "Tuple", name := "Tuple", cats := [List],
    uses_id := false, singleton := false,
    type_and_params := type_and_params_Tuple,
    save_object := save_object_Tuple,
    load_object := load_object_Tuple >);
  register_serialization_type(rec< HRF | key := "Tuple#Tup", name := "Tuple", instance := "Tup",
    cats := [Tup], uses_id := false, singleton := false,
    type_and_params := type_and_params_Tup, save_object := save_object_Tuple, load_object := load_object_Tup >);
  register_serialization_type(rec< HRF | key := "Set#SetIndx", name := "Set", instance := "SetIndx",
    cats := [SetIndx], uses_id := false, singleton := false,
    type_and_params := type_and_params_SetIndx, save_object := save_object_Vector, load_object := load_object_SetIndx >);
  register_serialization_type(rec< HRF | key := "Set", name := "Set", cats := [SetEnum],
    uses_id := false, singleton := false,
    type_and_params := type_and_params_Set, save_object := save_object_Vector, load_object := load_object_Set >);
  register_serialization_type(rec< HRF | key := "Dict", name := "Dict", cats := [Assoc],
    uses_id := false, singleton := false,
    type_and_params := type_and_params_Dict,
    save_object := save_object_Dict,
    load_type_and_params := load_type_and_params_Dict,
    load_object := load_object_Dict >);
  register_serialization_type(rec< HRF | key := "Matrix", name := "Matrix",
    uses_id := false, singleton := false,
    load_object := load_object_Matrix >);
  register_serialization_type(rec< HRF | key := "MultiDimArray", name := "MultiDimArray",
    uses_id := false, singleton := false,
    load_type_and_params := load_type_and_params_MultiDimArray, load_object := load_object_MultiDimArray >);
  register_serialization_type(rec< HRF | key := "NamedTuple", name := "NamedTuple",
    uses_id := false, singleton := false,
    load_type_and_params := load_type_and_params_NamedTuple,
    load_object := load_object_NamedTuple >);
end procedure;
