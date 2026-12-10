// ---------------------------------------------------------------------------
// Groups.m -- permutation groups and matrix groups
// (Oscar: src/Serialization/Groups.jl)
//
//   Magma GrpPerm <-> Oscar PermGroup   data {degree, gens: [image lists]}
//   Magma GrpMat  <-> Oscar MatGroup    params {base_ring, degree}, data {gens: [matrices]}
// ---------------------------------------------------------------------------

import "Core.m": HRF, TPNone, TPObj, TPDict, register_serialization_type, HandlerFor,
                 begin_dict_node, end_dict_node, begin_array_node, end_array_node, save_data_basic,
                 load_node, end_load_node, load_array_node, LoadNodeValue, NodeValue,
                 ElemTypeAndParams, load_object, ParseInteger;

// ---------------------------------------------------------------------------
// Permutation groups
// ---------------------------------------------------------------------------

// Oscar stores a permutation as the list of images up to the largest moved
// point (the identity is []); Magma needs all n images.
function FullImageList(imgs, n)
  L := [ParseInteger(x) : x in imgs];
  return L cat [#L + 1..n];
end function;

// The image list of g as JSON array of integer strings
procedure SavePermImages(s, g)
  begin_array_node(s);
  for i in Eltseq(g) do
    save_data_basic(s, i);
  end for;
  end_array_node(s);
end procedure;

// PermGroup (uses_id): {"_type": "PermGroup", "data": {"degree": "5",
// "gens": [[images of gen 1], ...]}}.  Oscar may add "attrs" (order, ...), which
// are ignored.  PermGroupElem: params the group, data the image list.
procedure save_object_PermGroup(s, G)
  begin_dict_node(s);
  save_data_basic(s, Degree(G) : key := "degree");
  begin_array_node(s : key := "gens");
  for i in [1..Ngens(G)] do
    SavePermImages(s, G.i);
  end for;
  end_array_node(s);
  end_dict_node(s);
end procedure;

function load_object_PermGroup(s, p)
  n := ParseInteger(LoadNodeValue(s, "degree"));
  S := Sym(n);
  gens := [S | ];
  for g in LoadNodeValue(s, "gens") do
    Append(~gens, S ! FullImageList(g, n));
  end for;
  G := sub< S | gens >;
  return G;
end function;

function type_and_params_PermGroupElem(g)
  return TPObj("PermGroupElem", Parent(g));
end function;

procedure save_object_PermGroupElem(s, g)
  SavePermImages(s, g);
end procedure;

function load_object_PermGroupElem(s, G)
  return G ! FullImageList(NodeValue(s), Degree(G));
end function;

// ---------------------------------------------------------------------------
// Matrix groups
// ---------------------------------------------------------------------------

function BaseIntJson(n)
  A := AssociativeArray();
  A["_type"] := "Base.Int";
  A["data"] := IntegerToString(n);
  return A;
end function;

// MatGroup (uses_id): params {"base_ring": <ring>, "degree": {"_type": "Base.Int", "data": "2"}},
// data {"gens": [<matrix>, ...]} (matrices as MatElem data).  Oscar's optional
// "descr" (e.g. "GL") is ignored.  MatGroupElem: params the group, data the matrix.
function type_and_params_MatGroup(G)
  E := [* *];
  Append(~E, <"base_ring", "obj", BaseRing(G)>);
  Append(~E, <"degree", "json", BaseIntJson(Degree(G))>);
  return TPDict("MatGroup", E);
end function;

procedure SaveMatrixRows(s, M, sv)
  begin_array_node(s);
  for i in [1..Nrows(M)] do
    begin_array_node(s);
    for j in [1..Ncols(M)] do
      sv(s, M[i, j]);
    end for;
    end_array_node(s);
  end for;
  end_array_node(s);
end procedure;

function LoadMatrixRows(s, R, n, ltp)
  E := [R | ];
  for i in [1..load_array_node(s)] do
    load_node(s, i);
    for j in [1..load_array_node(s)] do
      Append(~E, R ! load_object(s, ltp : key := j));
    end for;
    end_load_node(s);
  end for;
  return Matrix(R, n, n, E);
end function;

procedure save_object_MatGroup(s, G)
  R := BaseRing(G);
  h := HandlerFor(Zero(R));
  sv := h`save_object;
  begin_dict_node(s);
  begin_array_node(s : key := "gens");
  for i in [1..Ngens(G)] do
    SaveMatrixRows(s, Matrix(G.i), sv);
  end for;
  end_array_node(s);
  end_dict_node(s);
end procedure;

function load_object_MatGroup(s, p)
  R := p["base_ring"];
  n := p["degree"];
  ltp := ElemTypeAndParams(R);
  gens := [];
  m := load_array_node(s : key := "gens");
  for i in [1..m] do
    load_node(s, i);
    Append(~gens, LoadMatrixRows(s, R, n, ltp));
    end_load_node(s);
  end for;
  end_load_node(s);
  if #gens eq 0 then
    G := MatrixGroup< n, R | [IdentityMatrix(R, n)] >;
  else
    G := MatrixGroup< n, R | gens >;
  end if;
  return G;
end function;

function type_and_params_MatGroupElem(g)
  return TPObj("MatGroupElem", Parent(g));
end function;

procedure save_object_MatGroupElem(s, g)
  M := Matrix(g);
  h := HandlerFor(Zero(BaseRing(M)));
  SaveMatrixRows(s, M, h`save_object);
end procedure;

// Coercion into G tests membership, which Magma cannot always do (e.g.
// infinite groups over Q). Oscar loads elements without a check; we fall
// back to the general linear group then.
function load_object_MatGroupElem(s, G)
  R := BaseRing(G);
  M := LoadMatrixRows(s, R, Degree(G), ElemTypeAndParams(R));
  try
    return G ! M;
  catch e
    dummy := 0;
  end try;
  return GL(Degree(G), R) ! M;
end function;

// Called once from Init.m
procedure RegisterGroupTypes()
  register_serialization_type(rec< HRF | key := "PermGroup", name := "PermGroup", cats := [GrpPerm],
    uses_id := true, singleton := false, save_object := save_object_PermGroup, load_object := load_object_PermGroup >);
  register_serialization_type(rec< HRF | key := "PermGroupElem", name := "PermGroupElem", cats := [GrpPermElt],
    uses_id := false, singleton := false,
    type_and_params := type_and_params_PermGroupElem, save_object := save_object_PermGroupElem, load_object := load_object_PermGroupElem >);
  register_serialization_type(rec< HRF | key := "MatGroup", name := "MatGroup", cats := [GrpMat],
    uses_id := true, singleton := false,
    type_and_params := type_and_params_MatGroup, save_object := save_object_MatGroup, load_object := load_object_MatGroup >);
  register_serialization_type(rec< HRF | key := "MatGroupElem", name := "MatGroupElem", cats := [GrpMatElt],
    uses_id := false, singleton := false,
    type_and_params := type_and_params_MatGroupElem, save_object := save_object_MatGroupElem, load_object := load_object_MatGroupElem >);
end procedure;
