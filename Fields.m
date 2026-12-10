// ---------------------------------------------------------------------------
// Fields.m -- finite fields, number fields, real and complex fields
//
//   Magma FldFin              <-> Oscar FqField ("FiniteField", _instance FqField)
//   Magma FldNum/FldQuad/FldCyc <-> AbsSimpleNumField, Hecke.RelSimpleNumField,
//                               AbsNonSimpleNumField, Hecke.RelNonSimpleNumField
//   Magma FldRe / FldCom      <-> ArbField / AcbField
// Load only: fpField, FpField, fqPolyRepField and their elements, Float64.
// ---------------------------------------------------------------------------

import "Core.m": HRF, TPNone, TPObj, register_serialization_type, RegisterAlias, HandlerFor,
                 begin_dict_node, end_dict_node, begin_array_node, end_array_node, save_data_basic,
                 load_node, end_load_node, load_array_node, LoadNodeValue, NodeValue,
                 ElemTypeAndParams, load_object, HasParams, ParseInteger, ParseRational, RationalString;
import "Rings.m": save_object_PolyRingElem, load_object_PolyRingElem, save_object_MPolyRingElem;

// ---------------------------------------------------------------------------
// Finite fields
// ---------------------------------------------------------------------------

// Finite fields (Magma FldFin), uses_id, Oscar type name "FiniteField" with
// _instance "FqField":
//   prime field: {"_type": {"name": "FiniteField", "_instance": "FqField"}, "data": "7"}
//   extension:   params the polynomial ring of the defining polynomial (over
//                the subfield), data the defining polynomial
// fpField, FpField (instances) and fqPolyRepField are loaded the same way.
function type_and_params_FqField(K)
  if IsPrimeField(K) then
    return TPNone("FiniteField#FqField");
  end if;
  return TPObj("FiniteField#FqField", Parent(DefiningPolynomial(K)));
end function;

procedure save_object_FqField(s, K)
  if IsPrimeField(K) then
    save_data_basic(s, #K);
  else
    save_object_PolyRingElem(s, DefiningPolynomial(K));
  end if;
end procedure;

// No params: the data is the (prime) order; params: polynomial ring of the
// defining polynomial
function load_object_FqField(s, p)
  if not HasParams(p) then
    return FiniteField(ParseInteger(NodeValue(s)));
  end if;
  f := load_object_PolyRingElem(s, p);
  F := BaseRing(p);
  K := ext< F | f >;
  return K;
end function;

// FqFieldElem: params the field; data "3" in prime fields, otherwise the
// element as polynomial in the generator (PolyRingElem data)
function type_and_params_FqFieldElem(x)
  return TPObj("FqFieldElem", Parent(x));
end function;

procedure save_object_FqFieldElem(s, x)
  K := Parent(x);
  if IsPrimeField(K) then
    save_data_basic(s, Integers() ! x);
    return;
  end if;
  R := Parent(DefiningPolynomial(K));
  f := R ! Eltseq(x, BaseRing(R));
  save_object_PolyRingElem(s, f);
end procedure;

function load_object_FqFieldElem(s, K)
  if IsPrimeField(K) then
    return K ! ParseInteger(NodeValue(s));
  end if;
  R := Parent(DefiningPolynomial(K));
  f := load_object_PolyRingElem(s, R);
  return Evaluate(f, K.1);
end function;

// ---------------------------------------------------------------------------
// Number fields
// ---------------------------------------------------------------------------

// Number fields: FldNum, FldQuad and FldCyc are mapped to
//   AbsSimpleNumField, Hecke.RelSimpleNumField   data {"def_pol": ..., "var": "a"}
//   AbsNonSimpleNumField, Hecke.RelNonSimpleNumField  data {"def_pols": [...], "vars": [...]}
// with params the polynomial ring of the defining polynomial(s), uses_id.
// Note: NumberField([f, g]) is a tower in Magma (saved as relative field);
// NumberField([f, g] : Abs := true) is a non-simple field.
function IsSimpleNumberField(K)
  if Type(K) ne FldNum then
    return true;    // FldQuad, FldCyc
  end if;
  return IsSimple(K);
end function;

function IsAbsoluteNumberField(K)
  if Type(K) ne FldNum then
    return true;
  end if;
  return IsAbsoluteField(K);
end function;

// Defining polynomial(s) as a sequence
function NumberFieldDefiningPolys(K)
  f := DefiningPolynomial(K);
  if Type(f) eq SeqEnum then
    return f;
  end if;
  return [f];
end function;

// Polynomial ring of the defining polynomial(s), over Q instead of Z
function NumberFieldPolyRing(K)
  R := Parent(NumberFieldDefiningPolys(K)[1]);
  if Type(BaseRing(R)) eq RngInt then
    return PolynomialRing(Rationals());
  end if;
  return R;
end function;

function NumberFieldGeneratorNames(K)
  return [Sprint(K.i) : i in [1..Ngens(K)]];
end function;

function CreateNumberField(f)
  try
    K := NumberField(f : Check := false, DoLinearExtension := true);
    return K;
  catch e
    dummy := 0;
  end try;
  K := NumberField(f);
  return K;
end function;

function NumberFieldTypeAndParamsFn(key)
  return function(K)
    return TPObj(key, NumberFieldPolyRing(K));
  end function;
end function;

procedure save_object_SimpleNumField(s, K)
  R := NumberFieldPolyRing(K);
  begin_dict_node(s);
  save_object_PolyRingElem(s, R ! DefiningPolynomial(K) : key := "def_pol");
  save_data_basic(s, Sprint(K.1) : key := "var");
  end_dict_node(s);
end procedure;

function load_object_SimpleNumField(s, R)
  load_node(s, "def_pol");
  f := load_object_PolyRingElem(s, R);
  end_load_node(s);
  K := CreateNumberField(f);
  AssignNames(~K, [LoadNodeValue(s, "var")]);
  return K;
end function;

// "_instance": "FldQuad" -- QuadraticField(d) for the defining polynomial x^2 - d
// (Magma writes the squarefree d, so the generator is the same)
function load_object_QuadraticField(s, R)
  K := load_object_SimpleNumField(s, R);
  f := DefiningPolynomial(K);
  c := Eltseq(f);
  try
    if #c eq 3 and c[2] eq 0 and c[3] eq 1 and IsIntegral(c[1]) then
      Q := QuadraticField(Integers() ! (-c[1]));
      AssignNames(~Q, [LoadNodeValue(s, "var")]);
      return Q;
    end if;
  catch e
    dummy := 0;
  end try;
  return K;
end function;

// "_instance": "FldCyc" -- CyclotomicField(n) for the n with Phi_n = defining polynomial
function load_object_CyclotomicField(s, R)
  load_node(s, "def_pol");
  f := load_object_PolyRingElem(s, R);
  end_load_node(s);
  deg := Degree(f);
  c := Eltseq(f);
  for n in [1..2 * deg^2 + 2] do
    if EulerPhi(n) eq deg and Eltseq(CyclotomicPolynomial(n)) eq c then
      K := CyclotomicField(n);
      AssignNames(~K, [LoadNodeValue(s, "var")]);
      return K;
    end if;
  end for;
  return load_object_SimpleNumField(s, R);
end function;

procedure save_object_NonSimpleNumField(s, K)
  R := NumberFieldPolyRing(K);
  begin_dict_node(s);
  begin_array_node(s : key := "def_pols");
  for f in NumberFieldDefiningPolys(K) do
    save_object_PolyRingElem(s, R ! f);
  end for;
  end_array_node(s);
  begin_array_node(s : key := "vars");
  for v in NumberFieldGeneratorNames(K) do
    save_data_basic(s, v);
  end for;
  end_array_node(s);
  end_dict_node(s);
end procedure;

function load_object_NonSimpleNumField(s, R)
  pols := [R | ];
  n := load_array_node(s : key := "def_pols");
  for i in [1..n] do
    load_node(s, i);
    Append(~pols, load_object_PolyRingElem(s, R));
    end_load_node(s);
  end for;
  end_load_node(s);
  // Abs := true gives a non-simple field; without it Magma builds a tower
  try
    K := NumberField(pols : Abs := true, Check := false);
  catch e
    K := NumberField(pols : Abs := true);
  end try;
  AssignNames(~K, [v : v in LoadNodeValue(s, "vars")]);
  return K;
end function;

function IsAbsSimpleNumberField(K)
  return IsSimpleNumberField(K) and IsAbsoluteNumberField(K);
end function;

function IsRelSimpleNumberField(K)
  return IsSimpleNumberField(K) and not IsAbsoluteNumberField(K);
end function;

function IsAbsNonSimpleNumberField(K)
  return (not IsSimpleNumberField(K)) and IsAbsoluteNumberField(K);
end function;

function IsRelNonSimpleNumberField(K)
  return (not IsSimpleNumberField(K)) and not IsAbsoluteNumberField(K);
end function;

// --- elements of simple fields: polynomial in the generator ---

// elements of simple fields: polynomial in the generator (PolyRingElem data)
procedure save_object_SimpleNumFieldElem(s, x)
  R := NumberFieldPolyRing(Parent(x));
  save_object_PolyRingElem(s, R ! Eltseq(x));
end procedure;

function load_object_SimpleNumFieldElem(s, K)
  f := load_object_PolyRingElem(s, NumberFieldPolyRing(K));
  return K ! Evaluate(f, K.1);
end function;

// --- elements of non-simple fields: multivariate polynomial in the generators,
//     of degree < deg(f_i) in the i-th variable ---

// Elements of non-simple fields: multivariate polynomial in the generators
// (MPolyRingElem data) with degree < deg(f_i) in the i-th variable.
// This lists the exponent vectors of that basis.
function NumberFieldExponentBox(degs)
  exps := [[Integers() | ]];
  for i in [1..#degs] do
    exps := [e cat [j] : j in [0..degs[i] - 1], e in exps];
  end for;
  return exps;
end function;

function NumberFieldMonomial(K, e)
  x := K ! 1;
  for i in [1..#e] do
    x := x * K.i^e[i];
  end for;
  return x;
end function;

procedure save_object_NonSimpleNumFieldElem(s, x)
  K := Parent(x);
  F := BaseField(K);
  exps := NumberFieldExponentBox([Degree(f) : f in NumberFieldDefiningPolys(K)]);
  M := Matrix(F, [Eltseq(NumberFieldMonomial(K, e)) : e in exps]);
  c := Solution(M, Vector(F, Eltseq(x)));
  begin_array_node(s);
  for i in [1..#exps] do
    if c[i] ne 0 then
      h := HandlerFor(c[i]);
      sv := h`save_object;
      begin_array_node(s);
      begin_array_node(s);
      for t in exps[i] do
        save_data_basic(s, t);
      end for;
      end_array_node(s);
      sv(s, c[i]);
      end_array_node(s);
    end if;
  end for;
  end_array_node(s);
end procedure;

function load_object_NonSimpleNumFieldElem(s, K)
  ltp := ElemTypeAndParams(BaseField(K));
  x := K ! 0;
  for i in [1..load_array_node(s)] do
    load_node(s, i);
    e := [ParseInteger(t) : t in LoadNodeValue(s, 1)];
    c := load_object(s, ltp : key := 2);
    end_load_node(s);
    x +:= (K ! c) * NumberFieldMonomial(K, e);
  end for;
  return x;
end function;

function ParentSatisfiesFn(pred)
  return function(x)
    return pred(Parent(x));
  end function;
end function;

function ElementTypeAndParamsFn(key)
  return function(x)
    return TPObj(key, Parent(x));
  end function;
end function;

// ---------------------------------------------------------------------------
// Real and complex numbers: Oscar's ArbField / AcbField (ball arithmetic).
// Magma reals are written exactly (midpoint = the binary value, radius 0);
// the radius of loaded balls is ignored.
// ---------------------------------------------------------------------------

// Reals and complex numbers: Oscar's ArbField/AcbField (ball arithmetic).
//   ArbField: {"_type": "ArbField", "data": "64"} (precision in bits)
//   ArbFieldElem: params the field, data flint's arb_dump_str string
//      "<mid mantissa> <mid exponent> <rad mantissa> <rad exponent>" (hexadecimal)
//   AcbFieldElem: data [<real part>, <imaginary part>]
// Magma reals are written exactly (midpoint = the binary value, radius 0);
// the radius of loaded balls is ignored.  Magma precisions are in decimal
// digits, Oscar's in bits.
function BitsFromDigits(dg)
  return Ceiling(Rationals() ! dg * 33219280948873623 / 10^16);
end function;

// rounding (not ceiling) so that digits -> bits -> digits is the identity
function DigitsFromBits(b)
  return Max(1, Round(Rationals() ! b * 30102999566398120 / 10^17));
end function;

function HexIntegerString(n)
  if n lt 0 then
    return "-" cat HexIntegerString(-n);
  elif n eq 0 then
    return "0";
  end if;
  ds := Intseq(n, 16);
  return &cat ["0123456789abcdef"[ds[#ds - i + 1] + 1] : i in [1..#ds]];
end function;

function ParseHexInteger(s)
  sign := 1;
  t := s;
  if #t gt 0 and t[1] eq "-" then
    sign := -1;
    t := Substring(t, 2, #t - 1);
  end if;
  n := 0;
  for i in [1..#t] do
    k := Index("0123456789abcdef", t[i]);
    if k eq 0 then
      k := Index("0123456789ABCDEF", t[i]);
    end if;
    if k eq 0 then
      error "MaRDI: invalid hexadecimal number " cat s;
    end if;
    n := 16 * n + (k - 1);
  end for;
  return sign * n;
end function;

// flint's arb_dump_str for the Magma real x with (at least) B mantissa bits
function ArbDumpString(x, B)
  if x eq 0 then
    return "0 0 0 0";
  end if;
  RR := Parent(x);
  s := Sign(x);
  a := Abs(x);
  k := Floor(Log(a) / Log(RR ! 2));
  // B bits of mantissa; enlarge B until the scaled value is an integer, so
  // that the binary value of x is written exactly
  bits := B;
  y := a * (RR ! 2)^(bits - k);
  while y ne Round(y) and bits lt B + 256 do
    bits +:= 32;
    y := a * (RR ! 2)^(bits - k);
  end while;
  m := Round(y);
  e := k - bits;
  while m ne 0 and IsEven(m) do
    m := m div 2;
    e +:= 1;
  end while;
  return HexIntegerString(s * m) cat " " cat HexIntegerString(e) cat " 0 0";
end function;

// The midpoint of an arb_dump_str string as exact rational
function ArbLoadValue(str)
  parts := [t : t in Split(str, " ") | #t gt 0];
  if #parts lt 2 then
    error "MaRDI: invalid ArbFieldElem data " cat str;
  end if;
  m := ParseHexInteger(parts[1]);
  e := ParseHexInteger(parts[2]);
  if e ge 0 then
    return Rationals() ! (m * 2^e);
  end if;
  return Rationals() ! m / 2^(-e);
end function;

// Oscar's save writes the precision as plain value, but Oscar's load reads
// {"precision": ...} (a bug in Oscar); both are accepted.
function PrecisionInBits(s)
  d := NodeValue(s);
  if Type(d) eq Assoc then
    return ParseInteger(d["precision"]);
  end if;
  return ParseInteger(d);
end function;

procedure save_object_ArbField(s, R)
  save_data_basic(s, BitsFromDigits(Precision(R)));
end procedure;

function load_object_ArbField(s, p)
  return RealField(DigitsFromBits(PrecisionInBits(s)));
end function;

procedure save_object_ArbFieldElem(s, x)
  save_data_basic(s, ArbDumpString(x, BitsFromDigits(Precision(Parent(x)))));
end procedure;

function load_object_ArbFieldElem(s, R)
  return R ! ArbLoadValue(NodeValue(s));
end function;

procedure save_object_AcbField(s, C)
  save_data_basic(s, BitsFromDigits(Precision(C)));
end procedure;

function load_object_AcbField(s, p)
  return ComplexField(DigitsFromBits(PrecisionInBits(s)));
end function;

procedure save_object_AcbFieldElem(s, z)
  B := BitsFromDigits(Precision(Parent(z)));
  begin_array_node(s);
  save_data_basic(s, ArbDumpString(Real(z), B));
  save_data_basic(s, ArbDumpString(Imaginary(z), B));
  end_array_node(s);
end procedure;

function load_object_AcbFieldElem(s, C)
  RR := RealField(Precision(C));
  re := RR ! ArbLoadValue(LoadNodeValue(s, 1));
  im := RR ! ArbLoadValue(LoadNodeValue(s, 2));
  return (C ! re) + (C ! im) * C.1;
end function;

// ---------------------------------------------------------------------------
// p-adic fields: Stores {prime, precision} and elements as rationals
// ---------------------------------------------------------------------------

// p-adic fields: {"_type": "PadicField", "data": {"prime": "7", "precision": "20"}};
// elements {"_type": {"name": "PadicFieldElem", "params": <the field>}, "data": "3//49"},
procedure save_object_PadicField(s, P)
  begin_dict_node(s);
  save_data_basic(s, Prime(P) : key := "prime");
  save_data_basic(s, Precision(P) : key := "precision");
  end_dict_node(s);
end procedure;

function load_object_PadicField(s, p)
  return pAdicField(ParseInteger(LoadNodeValue(s, "prime")), ParseInteger(LoadNodeValue(s, "precision")));
end function;

function type_and_params_PadicFieldElem(x)
  return TPObj("PadicFieldElem", Parent(x));
end function;

function PadicToRational(x)
  if IsZero(x) then
    return Rationals() ! 0;
  end if;
  P := Parent(x);
  p := Prime(P);
  v := Valuation(x);
  u := x / (P ! p)^v;
  try
    n := Integers() ! (IntegerRing(P) ! u);
  catch e
    n := Integers() ! u;
  end try;
  return (Rationals() ! n) * (Rationals() ! p)^v;
end function;

procedure save_object_PadicFieldElem(s, x)
  save_data_basic(s, RationalString(PadicToRational(x)));
end procedure;

function load_object_PadicFieldElem(s, P)
  return P ! ParseRational(NodeValue(s));
end function;

// Called once from Init.m 
procedure RegisterFieldTypes()
  register_serialization_type(rec< HRF | key := "FiniteField#FqField", name := "FiniteField", instance := "FqField",
    instance_system := "Oscar",
    cats := [FldFin], uses_id := true, singleton := false,
    type_and_params := type_and_params_FqField, save_object := save_object_FqField, load_object := load_object_FqField >);
  RegisterAlias("FiniteField", "FiniteField#FqField");
  register_serialization_type(rec< HRF | key := "FiniteField#fpField", name := "FiniteField", instance := "fpField",
    uses_id := false, singleton := false, load_object := load_object_FqField >);
  register_serialization_type(rec< HRF | key := "FiniteField#FpField", name := "FiniteField", instance := "FpField",
    uses_id := false, singleton := false, load_object := load_object_FqField >);
  register_serialization_type(rec< HRF | key := "fqPolyRepField", name := "fqPolyRepField",
    uses_id := true, singleton := false, load_object := load_object_FqField >);
  register_serialization_type(rec< HRF | key := "FqFieldElem", name := "FqFieldElem", cats := [FldFinElt],
    uses_id := false, singleton := false,
    type_and_params := type_and_params_FqFieldElem, save_object := save_object_FqFieldElem, load_object := load_object_FqFieldElem >);
  for nm in ["fpFieldElem", "FpFieldElem", "fqPolyRepFieldElem"] do
    register_serialization_type(rec< HRF | key := nm, name := nm, uses_id := false, singleton := false,
      load_object := load_object_FqFieldElem >);
  end for;
  register_serialization_type(rec< HRF | key := "AbsSimpleNumField", name := "AbsSimpleNumField",
    cats := [FldNum], match := IsAbsSimpleNumberField, uses_id := true, singleton := false,
    type_and_params := NumberFieldTypeAndParamsFn("AbsSimpleNumField"), save_object := save_object_SimpleNumField, load_object := load_object_SimpleNumField >);
  register_serialization_type(rec< HRF | key := "AbsSimpleNumField#FldQuad", name := "AbsSimpleNumField",
    instance := "FldQuad", cats := [FldQuad], uses_id := true, singleton := false,
    type_and_params := NumberFieldTypeAndParamsFn("AbsSimpleNumField#FldQuad"),
    save_object := save_object_SimpleNumField, load_object := load_object_QuadraticField >);
  register_serialization_type(rec< HRF | key := "AbsSimpleNumField#FldCyc", name := "AbsSimpleNumField",
    instance := "FldCyc", cats := [FldCyc], uses_id := true, singleton := false,
    type_and_params := NumberFieldTypeAndParamsFn("AbsSimpleNumField#FldCyc"),
    save_object := save_object_SimpleNumField, load_object := load_object_CyclotomicField >);
  register_serialization_type(rec< HRF | key := "Hecke.RelSimpleNumField", name := "Hecke.RelSimpleNumField",
    cats := [FldNum], match := IsRelSimpleNumberField, uses_id := true, singleton := false,
    type_and_params := NumberFieldTypeAndParamsFn("Hecke.RelSimpleNumField"), save_object := save_object_SimpleNumField, load_object := load_object_SimpleNumField >);
  register_serialization_type(rec< HRF | key := "AbsNonSimpleNumField", name := "AbsNonSimpleNumField",
    cats := [FldNum], match := IsAbsNonSimpleNumberField, uses_id := true, singleton := false,
    type_and_params := NumberFieldTypeAndParamsFn("AbsNonSimpleNumField"), save_object := save_object_NonSimpleNumField, load_object := load_object_NonSimpleNumField >);
  register_serialization_type(rec< HRF | key := "Hecke.RelNonSimpleNumField", name := "Hecke.RelNonSimpleNumField",
    cats := [FldNum], match := IsRelNonSimpleNumberField, uses_id := true, singleton := false,
    type_and_params := NumberFieldTypeAndParamsFn("Hecke.RelNonSimpleNumField"), save_object := save_object_NonSimpleNumField, load_object := load_object_NonSimpleNumField >);
  register_serialization_type(rec< HRF | key := "AbsSimpleNumFieldElem", name := "AbsSimpleNumFieldElem",
    cats := [FldNumElt, FldQuadElt, FldCycElt], match := ParentSatisfiesFn(IsAbsSimpleNumberField), uses_id := false, singleton := false,
    type_and_params := ElementTypeAndParamsFn("AbsSimpleNumFieldElem"), save_object := save_object_SimpleNumFieldElem, load_object := load_object_SimpleNumFieldElem >);
  register_serialization_type(rec< HRF | key := "Hecke.RelSimpleNumFieldElem", name := "Hecke.RelSimpleNumFieldElem",
    cats := [FldNumElt, FldQuadElt, FldCycElt], match := ParentSatisfiesFn(IsRelSimpleNumberField), uses_id := false, singleton := false,
    type_and_params := ElementTypeAndParamsFn("Hecke.RelSimpleNumFieldElem"), save_object := save_object_SimpleNumFieldElem, load_object := load_object_SimpleNumFieldElem >);
  register_serialization_type(rec< HRF | key := "AbsNonSimpleNumFieldElem", name := "AbsNonSimpleNumFieldElem",
    cats := [FldNumElt, FldQuadElt, FldCycElt], match := ParentSatisfiesFn(IsAbsNonSimpleNumberField), uses_id := false, singleton := false,
    type_and_params := ElementTypeAndParamsFn("AbsNonSimpleNumFieldElem"), save_object := save_object_NonSimpleNumFieldElem, load_object := load_object_NonSimpleNumFieldElem >);
  register_serialization_type(rec< HRF | key := "Hecke.RelNonSimpleNumFieldElem", name := "Hecke.RelNonSimpleNumFieldElem",
    cats := [FldNumElt, FldQuadElt, FldCycElt], match := ParentSatisfiesFn(IsRelNonSimpleNumberField), uses_id := false, singleton := false,
    type_and_params := ElementTypeAndParamsFn("Hecke.RelNonSimpleNumFieldElem"), save_object := save_object_NonSimpleNumFieldElem, load_object := load_object_NonSimpleNumFieldElem >);
  register_serialization_type(rec< HRF | key := "ArbField", name := "ArbField", cats := [FldRe],
    uses_id := false, singleton := false, save_object := save_object_ArbField, load_object := load_object_ArbField >);
  register_serialization_type(rec< HRF | key := "ArbFieldElem", name := "ArbFieldElem", cats := [FldReElt],
    uses_id := false, singleton := false,
    type_and_params := ElementTypeAndParamsFn("ArbFieldElem"), save_object := save_object_ArbFieldElem, load_object := load_object_ArbFieldElem >);
  register_serialization_type(rec< HRF | key := "AcbField", name := "AcbField", cats := [FldCom],
    uses_id := false, singleton := false, save_object := save_object_AcbField, load_object := load_object_AcbField >);
  register_serialization_type(rec< HRF | key := "AcbFieldElem", name := "AcbFieldElem", cats := [FldComElt],
    uses_id := false, singleton := false,
    type_and_params := ElementTypeAndParamsFn("AcbFieldElem"), save_object := save_object_AcbFieldElem, load_object := load_object_AcbFieldElem >);
  register_serialization_type(rec< HRF | key := "PadicField", name := "PadicField", cats := [FldPad],
    uses_id := false, singleton := false, save_object := save_object_PadicField, load_object := load_object_PadicField >);
  register_serialization_type(rec< HRF | key := "PadicFieldElem", name := "PadicFieldElem", cats := [FldPadElt],
    uses_id := false, singleton := false,
    type_and_params := type_and_params_PadicFieldElem, save_object := save_object_PadicFieldElem, load_object := load_object_PadicFieldElem >);
end procedure;
