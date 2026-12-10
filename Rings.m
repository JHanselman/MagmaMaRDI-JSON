// ---------------------------------------------------------------------------
// Rings.m -- polynomial rings and their elements, graded rings, ideals,
// IdealGens (load only), quotient rings, matrices, Z/nZ, finitely generated abelian
// groups (used for gradings).
// (Oscar: src/Serialization/Rings.jl, Groups.jl)
// ---------------------------------------------------------------------------

import "Core.m": HRF, LTRF, TPNone, TPObj, TPDict, register_serialization_type, HandlerFor,
                 UUIDOf, CacheGet, CacheSet,
                 begin_dict_node, end_dict_node, begin_array_node, end_array_node,
                 save_data_basic, save_object,
                 load_node, end_load_node, load_array_node, LoadNodeValue, NodeValue, haskey,
                 load_object, ElemTypeAndParams, LoadParams, HasParams, ParseInteger, ParseBool,
                 WriteMrdi;

// ---------------------------------------------------------------------------
// Polynomial data (shared with Fields.m)
// ---------------------------------------------------------------------------

// Univariate polynomials: data [[exponent, coefficient], ...] for the non-zero
// coefficients, e.g. x^4 - 32x + 12/5 -> [["0","12//5"],["1","-32"],["4","1"]].
// The coefficients are written as data of the coefficient ring (no types).
// Also used for the defining polynomials of fields.
procedure save_object_PolyRingElem(s, f : key := false)
  begin_array_node(s : key := key);
  cs := Coefficients(f);
  if #cs gt 0 then
    h := HandlerFor(cs[1]);
    sv := h`save_object;
    for i in [1..#cs] do
      if not IsZero(cs[i]) then
        begin_array_node(s);
        save_data_basic(s, i - 1);
        sv(s, cs[i]);
        end_array_node(s);
      end if;
    end for;
  end if;
  end_array_node(s);
end procedure;

// R: the polynomial ring (params of PolyRingElem)
function load_object_PolyRingElem(s, R)
  n := load_array_node(s);
  if n eq 0 then
    return R ! 0;
  end if;
  K := BaseRing(R);
  ltp := ElemTypeAndParams(K);
  exps := [Integers() | ];
  vals := [K | ];
  for j in [1..n] do
    load_node(s, j);
    Append(~exps, ParseInteger(LoadNodeValue(s, 1)));
    Append(~vals, K ! load_object(s, ltp : key := 2));
    end_load_node(s);
  end for;
  cs := [K ! 0 : i in [0..Max(exps)]];
  for j in [1..n] do
    cs[exps[j] + 1] := vals[j];
  end for;
  return R ! cs;
end function;

// Multivariate polynomials: data [[[e1, ..., en], coefficient], ...]
procedure save_object_MPolyRingElem(s, f : key := false)
  begin_array_node(s : key := key);
  cs, ms := CoefficientsAndMonomials(f);
  if #cs gt 0 then
    h := HandlerFor(cs[1]);
    sv := h`save_object;
    for i in [1..#cs] do
      begin_array_node(s);
      begin_array_node(s);
      for e in Exponents(ms[i]) do
        save_data_basic(s, e);
      end for;
      end_array_node(s);
      sv(s, cs[i]);
      end_array_node(s);
    end for;
  end if;
  end_array_node(s);
end procedure;

// R: the polynomial ring (params of MPolyRingElem)
function load_object_MPolyRingElem(s, R)
  n := load_array_node(s);
  if n eq 0 then
    return R ! 0;
  end if;
  K := BaseRing(R);
  ltp := ElemTypeAndParams(K);
  cs := [];
  ms := [];
  for j in [1..n] do
    load_node(s, j);
    if Type(R) eq RngUPol then
      // a Polynomial of a ring with one symbol (loaded as univariate)
      Append(~ms, R.1^ParseInteger(LoadNodeValue(s, 1)[1]));
    else
      Append(~ms, Monomial(R, [ParseInteger(e) : e in LoadNodeValue(s, 1)]));
    end if;
    Append(~cs, K ! load_object(s, ltp : key := 2));
    end_load_node(s);
  end for;
  try
    return Polynomial(cs, ms);
  catch e
    dummy := 0;
  end try;
  return &+[cs[i] * ms[i] : i in [1..#cs]];
end function;

// ---------------------------------------------------------------------------
// Polynomial rings
// ---------------------------------------------------------------------------

// variable names of a polynomial ring as strings
function PolyRingVariableNames(R)
  try
    return [x : x in Names(R)];
  catch e
    dummy := 0;
  end try;
  return [Sprint(R.i) : i in [1..Rank(R)]];
end function;

// whether R is a graded ring with weights other than 1 (MPolyDecRing)
function HasNonTrivialWeights(R)
  try
    w := VariableWeights(R);
    return exists{x : x in w | x ne 1};
  catch e
    dummy := 0;
  end try;
  return false;
end function;

// Ideals of multivariate polynomial rings are RngMPol as well; this tells the
// ring itself apart from its ideals.
function IsFullPolynomialRing(R)
  try
    return R cmpeq Generic(R);
  catch e
    dummy := 0;
  end try;
  return true;
end function;

// A new (non-global) univariate polynomial ring.  Magma's default univariate
// ring over K is global, and AssignNames would rename it everywhere.
function NewUnivariatePolynomialRing(K, sym)
  try
    R := PolynomialRing(K : Global := false);
  catch e
    R := PolynomialRing(K);
  end try;
  AssignNames(~R, [sym]);
  return R;
end function;

function NewMultivariatePolynomialRing(K, syms)
  R := PolynomialRing(K, #syms);
  AssignNames(~R, syms);
  return R;
end function;

// PolyRing / MPolyRing (uses_id): {"_type": {"name": "PolyRing", "params": <coefficient ring>},
// "data": {"symbols": ["x"]}}
function type_and_params_PolyRing(R)
  return TPObj("PolyRing", BaseRing(R));
end function;

procedure save_object_PolyRing(s, R)
  begin_dict_node(s);
  begin_array_node(s : key := "symbols");
  save_data_basic(s, PolyRingVariableNames(R)[1]);
  end_array_node(s);
  end_dict_node(s);
end procedure;

function load_object_PolyRing(s, p)
  syms := LoadNodeValue(s, "symbols");
  return NewUnivariatePolynomialRing(p, syms[1]);
end function;

function type_and_params_PolyRingElem(f)
  return TPObj("PolyRingElem", Parent(f));
end function;

// --- ideals of multivariate polynomial rings (also of category RngMPol, so
//     this handler has to come first) ---

function IsProperIdealObject(I)
  return not IsFullPolynomialRing(I);
end function;

// MPolyIdeal: params the polynomial ring, data [<generator>, ...]
function type_and_params_MPolyIdeal(I)
  return TPObj("MPolyIdeal", Generic(I));
end function;

procedure save_object_MPolyIdeal(s, I)
  begin_array_node(s);
  for g in Basis(I) do
    save_object_MPolyRingElem(s, g);
  end for;
  end_array_node(s);
end procedure;

function load_object_MPolyIdeal(s, R)
  gens := [R | ];
  for i in [1..load_array_node(s)] do
    load_node(s, i);
    Append(~gens, load_object_MPolyRingElem(s, R));
    end_load_node(s);
  end for;
  I := ideal< R | gens >;
  return I;
end function;

// --- finitely generated abelian groups (needed for gradings) ---

// FinGenAbGroup (uses_id): data the relation matrix as a Julia
// Matrix{ZZRingElem}: one row per relation, one column per generator.
// Magma's GrpAb is written with its defining relations (RelationMatrix) on
// its generators A.1, ..., A.n; a group without relations gets one zero row,
// so that the number of generators is kept.  Loading builds the quotient of
// the free abelian group by the relations (Magma may present it on fewer
// generators, as AbelianGroup< X | R > does).
procedure save_object_FinGenAbGroup(s, G)
  n := Ngens(G);
  try
    M := RelationMatrix(G);
    rows := [[Integers() | M[i, j] : j in [1..Ncols(M)]] : i in [1..Nrows(M)]];
  catch e
    // no relation matrix available: the relations of the invariant form
    invs := Invariants(G);
    n := #invs;
    rows := [[Integers() | (i eq j) select invs[i] else 0 : j in [1..n]] : i in [1..n]];
  end try;
  if #rows eq 0 then
    rows := [[Integers() | 0 : j in [1..n]]];
  end if;
  begin_array_node(s);
  for r in rows do
    begin_array_node(s);
    for x in r do
      save_data_basic(s, x);
    end for;
    end_array_node(s);
  end for;
  end_array_node(s);
end procedure;

function load_object_FinGenAbGroup(s, p)
  d := NodeValue(s);    // a small matrix of integer strings
  if #d eq 0 then
    return AbelianGroup([Integers() | ]);
  end if;
  rows := [[Integers() | ParseInteger(x) : x in r] : r in d];
  nc := #rows[1];
  if nc eq 0 then
    return AbelianGroup([Integers() | ]);
  end if;
  F := FreeAbelianGroup(nc);
  G := quo< F | [F ! r : r in rows] >;
  return G;
end function;

// --- graded polynomial rings (Z-graded, positive weights) ---

// the group Z (cached, so that all graded rings share the same reference)
function IntegersAsAbelianGroup()
  ok, G := CacheGet("ZZ_group");
  if not ok then
    G := AbelianGroup([0]);
    CacheSet("ZZ_group", G);
  end if;
  return G;
end function;

// Oscar's forget_grading(R): an ungraded copy of R, stored with R so that it
// is the same object (the same reference) every time R is saved
function UngradedRing(R)
  try
    if assigned R`mardi_ungraded then
      return R`mardi_ungraded;
    end if;
  catch e
    dummy := 0;
  end try;
  S := NewMultivariatePolynomialRing(BaseRing(R), PolyRingVariableNames(R));
  try
    R`mardi_ungraded := S;
  catch e
    dummy := 0;
  end try;
  return S;
end function;

// MPolyDecRing (graded ring, uses_id):
//   params {"grading_group": <FinGenAbGroup>, "ring": <MPolyRing>},
//   data the degree of each variable as 1x1 matrix: [[["1"]], [["2"]]].
// Only Z-gradings with positive weights exist in Magma.
function load_object_MPolyDecRing(s, p)
  G := p["grading_group"];
  S := p["ring"];
  if Invariants(G) ne [0] then
    error "MaRDI: only Z-graded polynomial rings can be loaded into Magma";
  end if;
  w := [ParseInteger(x[1][1]) : x in NodeValue(s)];
  if exists{x : x in w | x le 0} then
    error "MaRDI: Magma's graded polynomial rings need positive weights";
  end if;
  R := PolynomialRing(BaseRing(S), w);
  AssignNames(~R, PolyRingVariableNames(S));
  try
    R`mardi_ungraded := S;
  catch e
    dummy := 0;
  end try;
  return R;
end function;

function IsGradedPolynomialRing(R)
  return IsFullPolynomialRing(R) and HasNonTrivialWeights(R);
end function;

function type_and_params_MPolyDecRing(R)
  E := [* *];
  Append(~E, <"grading_group", "obj", IntegersAsAbelianGroup()>);
  Append(~E, <"ring", "obj", UngradedRing(R)>);
  return TPDict("MPolyDecRing", E);
end function;

procedure save_object_MPolyDecRing(s, R)
  begin_array_node(s);
  for x in VariableWeights(R) do
    begin_array_node(s);         // the degree as 1x1 matrix [["x"]]
    begin_array_node(s);
    save_data_basic(s, x);
    end_array_node(s);
    end_array_node(s);
  end for;
  end_array_node(s);
end procedure;

function type_and_params_MPolyRing(R)
  return TPObj("MPolyRing", BaseRing(R));
end function;

procedure save_object_MPolyRing(s, R)
  begin_dict_node(s);
  begin_array_node(s : key := "symbols");
  for x in PolyRingVariableNames(R) do
    save_data_basic(s, x);
  end for;
  end_array_node(s);
  end_dict_node(s);
end procedure;

function load_object_MPolyRing(s, p)
  syms := [x : x in LoadNodeValue(s, "symbols")];
  if #syms eq 1 then
    // a PolynomialRing with one symbol is a univariate polynomial ring
    return NewUnivariatePolynomialRing(p, syms[1]);
  end if;
  return NewMultivariatePolynomialRing(p, syms);
end function;

// --- multivariate polynomial rings with a monomial order other than lex ---
//
// A Magma polynomial ring carries its monomial order; Oscar's MPolyRing has
// none.  Rings with Magma's default order (lex) are written as plain
// MPolyRing.  Other rings get "_instance": "RngMPol" and the order in the
// data, as Magma describes it (MonomialOrder(R)):
//   {"symbols": ["x", "y", "z"], "ordering": ["grevlex"]}
//   {"symbols": [...], "ordering": ["elim", "2"]}
// (integers as strings, sequences as arrays).  A system that does not know
// the instance loads the ring without the order.

// (rings in one variable are written with their order, so that they are not
// loaded as univariate polynomial rings)
function IsDefaultOrderRing(R)
  t := MonomialOrder(R);
  return #t eq 1 and t[1] eq "lex" and Rank(R) gt 1;
end function;

function IsOrderedPolynomialRing(R)
  return IsFullPolynomialRing(R) and not IsDefaultOrderRing(R);
end function;

function type_and_params_MPolyRing_RngMPol(R)
  return TPObj("MPolyRing#RngMPol", BaseRing(R));
end function;

// an argument of a Magma monomial order: string, integer or (nested)
// sequence of integers
procedure SaveOrderArgument(s, a)
  if Type(a) eq MonStgElt or Type(a) eq RngIntElt then
    save_data_basic(s, a);
  elif Type(a) eq SeqEnum then
    begin_array_node(s);
    for b in a do
      SaveOrderArgument(s, b);
    end for;
    end_array_node(s);
  else
    error "MaRDI: the monomial order argument " cat Sprint(a) cat " cannot be saved";
  end if;
end procedure;

function LoadOrderArgument(a)
  if Type(a) eq List then
    return [LoadOrderArgument(b) : b in a];
  elif Type(a) eq RngIntElt then
    return a;
  elif Type(a) eq MonStgElt and #a gt 0 and
       forall{i : i in [1..#a] | a[i] in "0123456789" or (i eq 1 and a[i] eq "-")} and a ne "-" then
    return ParseInteger(a);
  end if;
  return a;
end function;

procedure save_object_MPolyRing_RngMPol(s, R)
  begin_dict_node(s);
  begin_array_node(s : key := "symbols");
  for x in PolyRingVariableNames(R) do
    save_data_basic(s, x);
  end for;
  end_array_node(s);
  begin_array_node(s : key := "ordering");
  for a in MonomialOrder(R) do
    SaveOrderArgument(s, a);
  end for;
  end_array_node(s);
  end_dict_node(s);
end procedure;

function load_object_MPolyRing_RngMPol(s, K)
  syms := [x : x in LoadNodeValue(s, "symbols")];
  if not haskey(s, "ordering") then
    return NewMultivariatePolynomialRing(K, syms);
  end if;
  t := [* *];
  for a in LoadNodeValue(s, "ordering") do
    Append(~t, LoadOrderArgument(a));
  end for;
  n := #syms;
  if #t eq 1 then
    R := PolynomialRing(K, n, t[1]);
  elif #t eq 2 then
    R := PolynomialRing(K, n, t[1], t[2]);
  elif #t eq 3 then
    R := PolynomialRing(K, n, t[1], t[2], t[3]);
  elif #t eq 4 then
    R := PolynomialRing(K, n, t[1], t[2], t[3], t[4]);
  else
    error "MaRDI: cannot create a polynomial ring with the monomial order " cat Sprint(t);
  end if;
  AssignNames(~R, syms);
  return R;
end function;

function HasGradedParent(f)
  return HasNonTrivialWeights(Parent(f));
end function;

function type_and_params_MPolyDecRingElem(f)
  return TPObj("MPolyDecRingElem", Parent(f));
end function;

function type_and_params_MPolyRingElem(f)
  return TPObj("MPolyRingElem", Parent(f));
end function;

// ---------------------------------------------------------------------------
// Monomial orderings (only the orderings lex, deglex, degrevlex on all
// variables, which exist in both systems)
// ---------------------------------------------------------------------------

// Monomial orderings.  Oscar stores MonomialOrdering data
//   {"internal_ordering": {"ordering_symbol_as_type": "degrevlex", "vars": ["1","2","3"]},
//    "is_total": true}.
// Only lex / deglex / degrevlex on all variables exist in both systems
// (Magma: "lex", "glex", "grevlex").
function OscarOrderingSymbol(magma_order)
  if magma_order eq "lex" then
    return "lex";
  elif magma_order eq "glex" then
    return "deglex";
  elif magma_order eq "grevlex" then
    return "degrevlex";
  end if;
  error "MaRDI: the Magma monomial order " cat magma_order cat " has no serializable Oscar equivalent";
end function;

function MagmaOrderName(sym)
  if sym eq "lex" then
    return "lex";
  elif sym eq "deglex" then
    return "glex";
  elif sym eq "degrevlex" then
    return "grevlex";
  end if;
  error "MaRDI: the Oscar monomial ordering " cat sym cat " is not supported in Magma";
end function;

// data of a MonomialOrdering for the Magma order name and n variables
procedure save_object_MonomialOrdering(s, magma_order, n : key := false)
  begin_dict_node(s : key := key);
  begin_dict_node(s : key := "internal_ordering");
  save_data_basic(s, OscarOrderingSymbol(magma_order) : key := "ordering_symbol_as_type");
  begin_array_node(s : key := "vars");
  for i in [1..n] do
    save_data_basic(s, i);
  end for;
  end_array_node(s);
  end_dict_node(s);
  save_data_basic(s, true : key := "is_total");
  end_dict_node(s);
end procedure;

// the Magma order name for MonomialOrdering data on n variables
function load_object_MonomialOrdering(s, n)
  d := NodeValue(s);    // small: read as a whole
  if Type(d) ne Assoc or not IsDefined(d, "internal_ordering") or
     not IsDefined(d["internal_ordering"], "ordering_symbol_as_type") then
    error "MaRDI: only orderings lex, deglex, degrevlex on all variables are supported";
  end if;
  I := d["internal_ordering"];
  vars := [ParseInteger(v) : v in I["vars"]];
  if vars ne [1..n] then
    error "MaRDI: only monomial orderings on all variables (in their natural order) are supported";
  end if;
  return MagmaOrderName(I["ordering_symbol_as_type"]);
end function;

// the Magma order name of a polynomial ring (error for weighted orders etc.)
function MonomialOrderName(R)
  t := MonomialOrder(R);
  if #t ne 1 then
    error "MaRDI: the monomial order " cat Sprint(t) cat " of the ring cannot be serialized";
  end if;
  return t[1];
end function;

// R itself if it has the order already, otherwise a copy with that order
function RingWithOrder(R, ord)
  t := MonomialOrder(R);
  if #t eq 1 and t[1] eq ord then
    return R;
  end if;
  S := PolynomialRing(BaseRing(R), Rank(R), ord);
  AssignNames(~S, PolyRingVariableNames(R));
  return S;
end function;

// map a polynomial to a ring with the same number of variables
function ChangePolynomialRing(f, S)
  return Evaluate(f, [S.i : i in [1..Rank(S)]]);
end function;

// ---------------------------------------------------------------------------
// Quotient rings R/I
// ---------------------------------------------------------------------------

// representative of an element of R/I in R
function LiftQuotientElement(a)
  Q := Parent(a);
  R := PreimageRing(Q);
  try
    return R ! a;
  catch e
    dummy := 0;
  end try;
  h := hom< R -> Q | [Q.i : i in [1..Rank(R)]] >;
  return a @@ h;
end function;

// MPolyQuoRing (uses_id, Magma RngMPolRes):
//   mrdi: params the polynomial ring, data {"modulus": [<generator>, ...]}
//   (the monomial order is the one of the polynomial ring; Oscar adds its "ordering")
//   Oscar 1.8: params {"base_ring": <MPolyRing>, "ordering": "MonomialOrdering"},
//   data {"modulus": [<generator>, ...], "ordering": <MonomialOrdering data>}
procedure save_object_MPolyQuoRing(s, Q)
  R := PreimageRing(Q);
  begin_dict_node(s);
  begin_array_node(s : key := "modulus");
  for g in Basis(DivisorIdeal(Q)) do
    save_object_MPolyRingElem(s, g);
  end for;
  end_array_node(s);
  if not WriteMrdi() then
    save_object_MonomialOrdering(s, MonomialOrderName(R), Rank(R) : key := "ordering");
  end if;
  end_dict_node(s);
end procedure;

function load_object_MPolyQuoRing(s, p)
  R := Type(p) eq Assoc select p["base_ring"] else p;
  S := R;
  if haskey(s, "ordering") then
    load_node(s, "ordering");
    ord := load_object_MonomialOrdering(s, Rank(R));
    end_load_node(s);
    S := RingWithOrder(R, ord);
  end if;
  gens := [S | ];
  n := load_array_node(s : key := "modulus");
  for i in [1..n] do
    load_node(s, i);
    Append(~gens, ChangePolynomialRing(load_object_MPolyRingElem(s, R), S));
    end_load_node(s);
  end for;
  end_load_node(s);
  Q := quo< S | gens >;
  return Q;
end function;

function type_and_params_MPolyQuoRing(Q)
  if WriteMrdi() then
    return TPObj("MPolyQuoRing", PreimageRing(Q));
  end if;
  E := [* *];
  Append(~E, <"base_ring", "obj", PreimageRing(Q)>);
  Append(~E, <"ordering", "type", "MonomialOrdering">);
  return TPDict("MPolyQuoRing", E);
end function;

// MPolyQuoRingElem: params the quotient ring, data a representative in the
// polynomial ring (MPolyRingElem data)
function type_and_params_MPolyQuoRingElem(a)
  return TPObj("MPolyQuoRingElem", Parent(a));
end function;

procedure save_object_MPolyQuoRingElem(s, a)
  save_object_MPolyRingElem(s, LiftQuotientElement(a));
end procedure;

function load_object_MPolyQuoRingElem(s, Q)
  return Q ! load_object_MPolyRingElem(s, PreimageRing(Q));
end function;

// ---------------------------------------------------------------------------
// IdealGens (Oscar: generators of an ideal together with a monomial
// ordering, e.g. a Groebner basis).  Magma has no separate object for this:
// an ideal of a polynomial ring keeps the generators it was created with,
// and the monomial order belongs to the ring.  So IdealGens is loaded as
// the ideal generated by the generators, in a polynomial ring with the
// given order; the flags is_gb, is_reduced, keep_ordering are not kept.
// Magma ideals are always saved as MPolyIdeal (load only).
// ---------------------------------------------------------------------------

// params: {"base_ring": <ring>, "ordering_type": "MonomialOrdering"}, or (in
// newer Oscar versions) the ring itself;
// data: {"ordering": ..., "gens": [...], "is_gb": ..., ...}
function load_object_IdealGens(s, p)
  if Type(p) eq Assoc then
    R := p["base_ring"];
  else
    R := p;
  end if;
  load_node(s, "ordering");
  ord := load_object_MonomialOrdering(s, Rank(R));
  end_load_node(s);
  S := RingWithOrder(R, ord);
  gens := [S | ];
  n := load_array_node(s : key := "gens");
  for i in [1..n] do
    load_node(s, i);
    Append(~gens, ChangePolynomialRing(load_object_MPolyRingElem(s, R), S));
    end_load_node(s);
  end for;
  end_load_node(s);
  return ideal< S | gens >;
end function;

// ---------------------------------------------------------------------------
// Matrices: Oscar's MatElem with a (referenced) MatSpace as parent
// ---------------------------------------------------------------------------

function MatrixSpaceDimensions(MS)
  Z := Zero(MS);
  return Nrows(Z), Ncols(Z);
end function;

// One matrix space object per (base ring, nrows, ncols): Oscar stores the
// parent MatSpace of a matrix by reference, and Magma matrices do not have a
// unique parent of this kind.  This way all matrices of the same shape in a
// file share one MatSpace.
function CanonicalMatrixSpace(R, r, c)
  h := HandlerFor(R);
  if h`uses_id then
    rk := UUIDOf(R);
  else
    rk := h`key cat ":" cat Sprint(R);
  end if;
  k := "matspace|" cat rk cat "|" cat IntegerToString(r) cat "|" cat IntegerToString(c);
  ok, MS := CacheGet(k);
  if not ok then
    MS := RMatrixSpace(R, r, c);
    CacheSet(k, MS);
  end if;
  return MS;
end function;

// MatSpace (uses_id): params the base ring, data {"ncols": "3", "nrows": "2"}
function type_and_params_MatSpace(MS)
  return TPObj("MatSpace", BaseRing(MS));
end function;

procedure save_object_MatSpace(s, MS)
  r, c := MatrixSpaceDimensions(MS);
  begin_dict_node(s);
  save_data_basic(s, c : key := "ncols");
  save_data_basic(s, r : key := "nrows");
  end_dict_node(s);
end procedure;

// "_instance": "AlgMat" -- a matrix algebra (nrows = ncols)
function type_and_params_MatSpace_AlgMat(MS)
  return TPObj("MatSpace#AlgMat", BaseRing(MS));
end function;

function load_object_MatSpace_AlgMat(s, R)
  return MatrixAlgebra(R, ParseInteger(LoadNodeValue(s, "nrows")));
end function;

function load_object_MatSpace(s, R)
  return RMatrixSpace(R, ParseInteger(LoadNodeValue(s, "nrows")), ParseInteger(LoadNodeValue(s, "ncols")));
end function;

// MatElem: params the MatSpace, data [[row 1], [row 2], ...] with the entries
// as data of the base ring
procedure save_object_MatElem(s, M)
  nr := Nrows(M);
  nc := Ncols(M);
  begin_array_node(s);
  if nr * nc eq 0 then
    for i in [1..nr] do
      begin_array_node(s);
      end_array_node(s);
    end for;
  else
    E := Eltseq(M);
    h := HandlerFor(E[1]);
    sv := h`save_object;
    for i in [1..nr] do
      begin_array_node(s);
      for j in [1..nc] do
        sv(s, E[(i - 1) * nc + j]);
      end for;
      end_array_node(s);
    end for;
  end if;
  end_array_node(s);
end procedure;

// the base ring, dimensions and the (flat, row-major) entries of MatElem data
function MatrixEntries(s, MS)
  R := BaseRing(MS);
  nr, nc := MatrixSpaceDimensions(MS);
  E := [R | ];
  if nr * nc gt 0 then
    ltp := ElemTypeAndParams(R);
    for i in [1..load_array_node(s)] do
      load_node(s, i);
      for j in [1..load_array_node(s)] do
        Append(~E, R ! load_object(s, ltp : key := j));
      end for;
      end_load_node(s);
    end for;
  end if;
  return R, nr, nc, E;
end function;

// "_instance": "AlgMatElt" -- an element of the matrix algebra
function load_object_MatElem_AlgMatElt(s, MS)
  R, nr, nc, E := MatrixEntries(s, MS);
  A := MatrixAlgebra(R, nr);
  if nr eq 0 then
    return Zero(A);
  end if;
  return A ! E;
end function;

// "_instance": "ModMatRngElt" -- an element of RMatrixSpace(R, nr, nc)
// (KMatrixSpace over fields)
function load_object_MatElem_ModMatRngElt(s, MS)
  R, nr, nc, E := MatrixEntries(s, MS);
  M := RMatrixSpace(R, nr, nc);
  if nr * nc eq 0 then
    return Zero(M);
  end if;
  return M ! E;
end function;

// no _instance (e.g. files written by Oscar): Magma's Matrix(...)
function load_object_MatElem(s, MS)
  R, nr, nc, E := MatrixEntries(s, MS);
  if nr * nc eq 0 then
    return ZeroMatrix(R, nr, nc);
  end if;
  return Matrix(R, nr, nc, E);
end function;

// TP of a matrix for the handler with key k
function MatElemTypeAndParams(k, M)
  return TPObj(k, CanonicalMatrixSpace(BaseRing(M), Nrows(M), Ncols(M)));
end function;

function type_and_params_MatElem_AlgMatElt(M)
  return MatElemTypeAndParams("MatElem#AlgMatElt", M);
end function;

function type_and_params_MatElem_ModMatRngElt(M)
  return MatElemTypeAndParams("MatElem#ModMatRngElt", M);
end function;

function type_and_params_MatElem(M)
  return TPObj("MatElem", CanonicalMatrixSpace(BaseRing(M), Nrows(M), Ncols(M)));
end function;

// ---------------------------------------------------------------------------
// Z/nZ
// ---------------------------------------------------------------------------

// Z/nZ: {"_type": "Nemo.ZZModRing", "data": "12"} (Oscar's zzModRing can be loaded too);
// elements {"_type": {"name": "ZZModRingElem", "params": <the ring>}, "data": "5"}
procedure save_object_ZZModRing(s, R)
  save_data_basic(s, Modulus(R));
end procedure;

function load_object_ZZModRing(s, p)
  return Integers(ParseInteger(NodeValue(s)));
end function;

function type_and_params_ZZModRingElem(x)
  return TPObj("ZZModRingElem", Parent(x));
end function;

procedure save_object_ZZModRingElem(s, x)
  save_data_basic(s, Integers() ! x);
end procedure;

function load_object_ZZModRingElem(s, R)
  return R ! ParseInteger(NodeValue(s));
end function;

// ---------------------------------------------------------------------------
// Ring homomorphisms out of (quotients of) multivariate polynomial rings:
// Oscar's MPolyAnyMap, params {domain, codomain}, data {images: [...]}
// (maps with a non-trivial coefficient map are not supported)
// ---------------------------------------------------------------------------

// MPolyAnyMap: ring homomorphisms out of a polynomial ring or a quotient of one
//   params {"domain": <ring>, "codomain": <ring>}, data {"images": [<image of x1>, ...]}
// The images are data of codomain elements.  Maps with a coefficient map
// ("coeff_map") are not supported.
function DomainGenerators(D)
  if Type(D) eq RngMPolRes then
    return [D.i : i in [1..Rank(PreimageRing(D))]];
  end if;
  return [D.i : i in [1..Rank(D)]];
end function;

function IsPolynomialRingMap(f)
  D := Domain(f);
  if Type(D) eq RngMPol then
    return IsFullPolynomialRing(D);
  end if;
  return Type(D) eq RngMPolRes;
end function;

function type_and_params_MPolyAnyMap(f)
  E := [* *];
  Append(~E, <"domain", "obj", Domain(f)>);
  Append(~E, <"codomain", "obj", Codomain(f)>);
  return TPDict("MPolyAnyMap", E);
end function;

procedure save_object_MPolyAnyMap(s, f)
  begin_dict_node(s);
  begin_array_node(s : key := "images");
  for g in DomainGenerators(Domain(f)) do
    save_object(s, f(g));
  end for;
  end_array_node(s);
  end_dict_node(s);
end procedure;

function load_object_MPolyAnyMap(s, p)
  D := p["domain"];
  C := p["codomain"];
  if haskey(s, "coeff_map") then
    error "MaRDI: ring maps with a coefficient map are not supported";
  end if;
  ltp := ElemTypeAndParams(C);
  imgs := [C | ];
  n := load_array_node(s : key := "images");
  for i in [1..n] do
    Append(~imgs, C ! load_object(s, ltp : key := i));
  end for;
  end_load_node(s);
  f := hom< D -> C | imgs >;
  return f;
end function;

// ---------------------------------------------------------------------------
// Rational function fields (Magma FldFunRat). Magma's fields are saved as
// Oscar's FracField of their polynomial ring; Oscar's FracField and
// RationalFunctionField can both be loaded.
// ---------------------------------------------------------------------------

// FracField / FracElem (Magma FldFunRat):
//   FracField (uses_id): params the polynomial ring, data {"base_ring": <its data>}
//   FracElem: params the field, data [<numerator>, <denominator>]
// Oscar's RationalFunctionField (params the coefficient field, data
// {"symbol": "z"} or {"symbols": [...]}) is loaded as well; Magma's fields are
// always written as FracField.  This returns the polynomial ring of F.
function FractionFieldBaseRing(F)
  try
    return Integers(F);
  catch e
    dummy := 0;
  end try;
  return IntegerRing(F);
end function;

function type_and_params_FracField(F)
  return TPObj("FracField", FractionFieldBaseRing(F));
end function;

procedure save_object_FracField(s, F)
  begin_dict_node(s);
  save_object(s, FractionFieldBaseRing(F) : key := "base_ring");
  end_dict_node(s);
end procedure;

function load_object_FracField(s, R)
  F := FieldOfFractions(R);
  try
    AssignNames(~F, PolyRingVariableNames(R));
  catch e
    dummy := 0;
  end try;
  return F;
end function;

function type_and_params_FracElem(f)
  return TPObj("FracElem", Parent(f));
end function;

procedure save_object_FracElem(s, f)
  begin_array_node(s);
  save_object(s, Numerator(f));
  save_object(s, Denominator(f));
  end_array_node(s);
end procedure;

function load_object_FracElem(s, F)
  R := FractionFieldBaseRing(F);
  ltp := ElemTypeAndParams(R);
  num := R ! load_object(s, ltp : key := 1);
  den := R ! load_object(s, ltp : key := 2);
  return (F ! num) / (F ! den);
end function;

function load_object_RationalFunctionField(s, K)
  if haskey(s, "symbol") then
    F := FunctionField(K);
    syms := [LoadNodeValue(s, "symbol")];
  else
    syms := [x : x in LoadNodeValue(s, "symbols")];
    F := FunctionField(K, #syms);
  end if;
  AssignNames(~F, syms);
  return F;
end function;

// called once from Init.m (Magma does not run the top level code of
// package files that are never used directly)
procedure RegisterRingTypes()
  try
    AddAttribute(RngMPol, "mardi_ungraded");
  catch e
    dummy := 0;
  end try;
  // univariate rings: PolynomialRing (Oscar 1.8: PolyRing), with the hint
  // "_instance": {"Oscar": "PolyRing"} for Oscar
  register_serialization_type(rec< HRF | key := "PolyRing", name := "PolyRing", cats := [RngUPol],
    instance := "PolyRing", instance_system := "Oscar", instance_mrdi_only := true,
    uses_id := true, singleton := false,
    type_and_params := type_and_params_PolyRing, save_object := save_object_PolyRing, load_object := load_object_PolyRing >);
  register_serialization_type(rec< HRF | key := "PolyRingElem", name := "PolyRingElem", cats := [RngUPolElt],
    uses_id := false, singleton := false,
    type_and_params := type_and_params_PolyRingElem, save_object := save_object_PolyRingElem, load_object := load_object_PolyRingElem >);
  register_serialization_type(rec< HRF | key := "MPolyIdeal", name := "MPolyIdeal", cats := [RngMPol],
    uses_id := false, singleton := false,
    match := IsProperIdealObject, type_and_params := type_and_params_MPolyIdeal, save_object := save_object_MPolyIdeal, load_object := load_object_MPolyIdeal >);
  register_serialization_type(rec< HRF | key := "FinGenAbGroup", name := "FinGenAbGroup", cats := [GrpAb],
    uses_id := true, singleton := false,
    save_object := save_object_FinGenAbGroup,
    load_object := load_object_FinGenAbGroup >);
  register_serialization_type(rec< HRF | key := "MPolyDecRing", name := "MPolyDecRing", cats := [RngMPol],
    uses_id := true, singleton := false,
    match := IsGradedPolynomialRing, type_and_params := type_and_params_MPolyDecRing,
    save_object := save_object_MPolyDecRing, load_object := load_object_MPolyDecRing >);
  // rings with a monomial order other than lex (Magma's default)
  register_serialization_type(rec< HRF | key := "MPolyRing#RngMPol", name := "MPolyRing", instance := "RngMPol",
    cats := [RngMPol], uses_id := true, singleton := false,
    match := IsOrderedPolynomialRing, type_and_params := type_and_params_MPolyRing_RngMPol,
    save_object := save_object_MPolyRing_RngMPol, load_object := load_object_MPolyRing_RngMPol >);
  register_serialization_type(rec< HRF | key := "MPolyRing", name := "MPolyRing", cats := [RngMPol],
    uses_id := true, singleton := false,
    match := IsFullPolynomialRing, type_and_params := type_and_params_MPolyRing,
    save_object := save_object_MPolyRing, load_object := load_object_MPolyRing >);
  register_serialization_type(rec< HRF | key := "MPolyDecRingElem", name := "MPolyDecRingElem", cats := [RngMPolElt],
    uses_id := false, singleton := false,
    match := HasGradedParent, type_and_params := type_and_params_MPolyDecRingElem,
    save_object := save_object_MPolyRingElem, load_object := load_object_MPolyRingElem >);
  register_serialization_type(rec< HRF | key := "MPolyRingElem", name := "MPolyRingElem", cats := [RngMPolElt],
    uses_id := false, singleton := false,
    type_and_params := type_and_params_MPolyRingElem, save_object := save_object_MPolyRingElem, load_object := load_object_MPolyRingElem >);
  register_serialization_type(rec< HRF | key := "MPolyQuoRing", name := "MPolyQuoRing", cats := [RngMPolRes],
    uses_id := true, singleton := false,
    type_and_params := type_and_params_MPolyQuoRing, save_object := save_object_MPolyQuoRing, load_object := load_object_MPolyQuoRing >);
  register_serialization_type(rec< HRF | key := "MPolyQuoRingElem", name := "MPolyQuoRingElem", cats := [RngMPolResElt],
    uses_id := false, singleton := false,
    type_and_params := type_and_params_MPolyQuoRingElem, save_object := save_object_MPolyQuoRingElem, load_object := load_object_MPolyQuoRingElem >);
  register_serialization_type(rec< HRF | key := "IdealGens", name := "IdealGens",
    uses_id := false, singleton := false, load_object := load_object_IdealGens >);
  register_serialization_type(rec< HRF | key := "MatSpace", name := "MatSpace", cats := [ModMatRng, ModMatFld],
    uses_id := true, singleton := false,
    type_and_params := type_and_params_MatSpace, save_object := save_object_MatSpace, load_object := load_object_MatSpace >);
  register_serialization_type(rec< HRF | key := "MatSpace#AlgMat", name := "MatSpace", instance := "AlgMat",
    cats := [AlgMat], uses_id := true, singleton := false,
    type_and_params := type_and_params_MatSpace_AlgMat, save_object := save_object_MatSpace,
    load_object := load_object_MatSpace_AlgMat >);
  // matrices: the default handler (no _instance) is only used for loading
  register_serialization_type(rec< HRF | key := "MatElem", name := "MatElem",
    uses_id := false, singleton := false,
    type_and_params := type_and_params_MatElem, save_object := save_object_MatElem, load_object := load_object_MatElem >);
  register_serialization_type(rec< HRF | key := "MatElem#AlgMatElt", name := "MatElem", instance := "AlgMatElt",
    cats := [AlgMatElt], uses_id := false, singleton := false,
    type_and_params := type_and_params_MatElem_AlgMatElt, save_object := save_object_MatElem,
    load_object := load_object_MatElem_AlgMatElt >);
  register_serialization_type(rec< HRF | key := "MatElem#ModMatRngElt", name := "MatElem", instance := "ModMatRngElt",
    cats := [ModMatRngElt, ModMatFldElt], uses_id := false, singleton := false,
    type_and_params := type_and_params_MatElem_ModMatRngElt, save_object := save_object_MatElem,
    load_object := load_object_MatElem_ModMatRngElt >);
  register_serialization_type(rec< HRF | key := "Nemo.ZZModRing", name := "Nemo.ZZModRing", cats := [RngIntRes],
    uses_id := false, singleton := false, save_object := save_object_ZZModRing, load_object := load_object_ZZModRing >);
  register_serialization_type(rec< HRF | key := "Nemo.zzModRing", name := "Nemo.zzModRing",
    uses_id := false, singleton := false, load_object := load_object_ZZModRing >);
  register_serialization_type(rec< HRF | key := "ZZModRingElem", name := "ZZModRingElem", cats := [RngIntResElt],
    uses_id := false, singleton := false,
    type_and_params := type_and_params_ZZModRingElem, save_object := save_object_ZZModRingElem, load_object := load_object_ZZModRingElem >);
  register_serialization_type(rec< HRF | key := "MPolyAnyMap", name := "MPolyAnyMap", cats := ["Map"],
    match := IsPolynomialRingMap, uses_id := false, singleton := false,
    type_and_params := type_and_params_MPolyAnyMap, save_object := save_object_MPolyAnyMap, load_object := load_object_MPolyAnyMap >);
  register_serialization_type(rec< HRF | key := "FracField", name := "FracField", cats := [FldFunRat],
    uses_id := true, singleton := false,
    type_and_params := type_and_params_FracField, save_object := save_object_FracField, load_object := load_object_FracField >);
  register_serialization_type(rec< HRF | key := "FracElem", name := "FracElem",
    cats := ["FldFunRatElt", "FldFunRatUElt", "FldFunRatMElt"],
    uses_id := false, singleton := false,
    type_and_params := type_and_params_FracElem, save_object := save_object_FracElem, load_object := load_object_FracElem >);
  register_serialization_type(rec< HRF | key := "RationalFunctionField", name := "RationalFunctionField",
    uses_id := true, singleton := false, load_object := load_object_RationalFunctionField >);
  register_serialization_type(rec< HRF | key := "RationalFunctionFieldElem", name := "RationalFunctionFieldElem",
    uses_id := false, singleton := false, load_object := load_object_FracElem >);
  register_serialization_type(rec< HRF | key := "zzModRingElem", name := "zzModRingElem",
    uses_id := false, singleton := false, load_object := load_object_ZZModRingElem >);
end procedure;
