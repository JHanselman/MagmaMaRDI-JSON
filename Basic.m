// ---------------------------------------------------------------------------
// Basic.m -- integers, rationals, booleans, strings, nothing, floats
// ---------------------------------------------------------------------------

import "Core.m": HRF, TPNone, TPObj, register_serialization_type, save_data_basic, NodeValue,
                 ParseInteger, ParseRational, ParseBool, RationalString;
import "Json.m": DecimalToRational;

// ZZ and QQ are singletons.
function load_object_ZZRing(s, p)
  return Integers();
end function;

function load_object_QQField(s, p)
  return Rationals();
end function;

// Magma integers are always written as ZZRingElem.
function type_and_params_ZZRingElem(x)
  return TPObj("ZZRingElem", Integers());
end function;

// data: a JSON number below 2^53, the decimal string otherwise
procedure save_object_ZZRingElem(s, x)
  save_data_basic(s, x);
end procedure;

function load_object_ZZRingElem(s, p)
  return ParseInteger(NodeValue(s));
end function;

// Rationals
function type_and_params_QQFieldElem(x)
  return TPObj("QQFieldElem", Rationals());
end function;

// data: "num//den", or "num"
procedure save_object_QQFieldElem(s, x)
  save_data_basic(s, RationalString(x));
end procedure;

function load_object_QQFieldElem(s, p)
  return ParseRational(NodeValue(s));
end function;

// Booleans
procedure save_object_Bool(s, x)
  save_data_basic(s, x);
end procedure;

function load_object_Bool(s, p)
  return ParseBool(NodeValue(s));
end function;

// For nothing we use the value MaRDINull() in Magma
function load_object_Nothing(s, p)
  return MaRDINull();
end function;

// Strings.  Julia Symbols are loaded as strings as well
procedure save_object_String(s, x)
  save_data_basic(s, x);
end procedure;

function load_object_String(s, p)
  d := NodeValue(s);
  if Type(d) ne MonStgElt then
    error "MaRDI: expected a string, got " cat Sprint(d);
  end if;
  return d;
end function;

// Floats: (load only; Magma reals are saved as ArbFieldElem)
function load_object_Float64(s, p)
  d := NodeValue(s);
  if Type(d) eq MonStgElt and (d eq "Inf" or d eq "-Inf" or d eq "NaN") then
    error "MaRDI: cannot represent the floating point value " cat d;
  end if;
  if Type(d) eq MonStgElt then
    q := DecimalToRational(d);
  else
    q := Rationals() ! d;
  end if;
  return RealField(17) ! q;
end function;

// The parent of Flpats
function load_object_Floats(s, p)
  return RealField(17);
end function;

// called once from Init.m 
procedure RegisterBasicTypes()
  register_serialization_type(rec< HRF | key := "ZZRing", name := "ZZRing", cats := [RngInt],
    uses_id := false, singleton := true, load_object := load_object_ZZRing >);
  register_serialization_type(rec< HRF | key := "QQField", name := "QQField", cats := [FldRat],
    uses_id := false, singleton := true, load_object := load_object_QQField >);
  register_serialization_type(rec< HRF | key := "ZZRingElem", name := "ZZRingElem", cats := [RngIntElt],
    uses_id := false, singleton := false,
    type_and_params := type_and_params_ZZRingElem, save_object := save_object_ZZRingElem, load_object := load_object_ZZRingElem >);
  for nm in ["Base.Int", "Int8", "Int16", "Int32", "Int64", "Int128", "UInt8",
             "UInt16", "UInt32", "UInt64", "UInt128", "BigInt"] do
    register_serialization_type(rec< HRF | key := nm, name := nm, uses_id := false, singleton := false,
      load_object := load_object_ZZRingElem >);
  end for;
  register_serialization_type(rec< HRF | key := "QQFieldElem", name := "QQFieldElem", cats := [FldRatElt],
    uses_id := false, singleton := false,
    type_and_params := type_and_params_QQFieldElem, save_object := save_object_QQFieldElem, load_object := load_object_QQFieldElem >);
  register_serialization_type(rec< HRF | key := "Bool", name := "Bool", cats := [BoolElt],
    uses_id := false, singleton := false, save_object := save_object_Bool, load_object := load_object_Bool >);
  register_serialization_type(rec< HRF | key := "Nothing", name := "Nothing", cats := [JsonNull],
    uses_id := false, singleton := true, load_object := load_object_Nothing >);
  register_serialization_type(rec< HRF | key := "String", name := "String", cats := [MonStgElt],
    uses_id := false, singleton := false, save_object := save_object_String, load_object := load_object_String >);
  register_serialization_type(rec< HRF | key := "Symbol", name := "Symbol",
    uses_id := false, singleton := false, load_object := load_object_String >);
  for nm in ["Float64", "Float32", "Float16"] do
    register_serialization_type(rec< HRF | key := nm, name := nm, uses_id := false, singleton := false,
      load_object := load_object_Float64 >);
  end for;
  register_serialization_type(rec< HRF | key := "Floats", name := "Floats", uses_id := false, singleton := true,
    load_object := load_object_Floats >);
end procedure;
