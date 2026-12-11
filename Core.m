// ---------------------------------------------------------------------------
// Core.m -- type registry and the generic (de)serialization machinery.
//
// Naming convention: functions that have a counterpart in Oscar's
// src/Serialization use Oscar's snake_case name. Everything that only
// exists on the Magma side uses CamelCase.
//
// The structure follows Oscar's main.jl and the cursor API of Oscar's
// serializers.jl:
//
//   Saving writes the file as a stream.  A handler never builds a JSON
//   value. Magma has no do-blocks, so every
//   begin_..._node(s : key := ...) is closed by end_dict_node(s) /
//   end_array_node(s).  The text goes into a buffer, or directly into a file
//   (MaRDISave), so the file is never held in memory as a JSON tree.
//
//   Loading moves a cursor through the document: load_node(s, key) enters
//   the child key (a string for objects, an index 1, 2, ... for arrays) and
//   end_load_node(s) goes back up, like Oscar's load_node(s, key) do ... end.
//   NodeValue(s) is the JSON value under the cursor (used for scalars).
//
// The backend behind these functions is the only part that knows how the
// JSON text is produced or stored: right now a buffered writer and the
// in-memory parse tree of Json.m.  A faster backend (e.g. C code in the
// Magma kernel: a tape parser and a streaming writer) can replace it without
// touching any handler.
//
// Every type name of the file format is served by one *handler*, a record
// of format HRF.  Adding support for a new type means writing (some of) the
// three functions below and registering a handler, 
//
// Fields of a handler (the functions are optional unless stated otherwise):
//   key        unique key: the type name, or "name#instance" if one type
//              name has several handlers that differ in their _instance
//   name       type name written to "_type" (Oscar's encode_type)  [required]
//   instance   value written to "_instance"; see below
//   instance_system  the system the instance belongs to ("Magma" if not set;
//              "Oscar" for Oscar's own instances such as FqField)
//   instance_mrdi_only  write the instance only in the mrdi namespace (a hint
//              for another system that Oscar 1.8 would not understand)
//   profile    the profile (namespace) the handler belongs to; "oscar" if not
//              set (see "Namespaces and profiles" below)
//   cats       Magma categories saved with this handler (Cat or, for names
//              that might not exist in every Magma version, a string)
//   match      function(obj) -> BoolElt, chooses between several handlers
//              for the same Magma category (e.g. ring vs. ideal: both RngMPol)
//   uses_id    objects are stored once under "_refs" and referred to by UUID
//              (Oscar's `uses_id` in @register_serialization_type)
//   singleton  only "_type" is written, there is no data (ZZ, QQ, nothing)
//   type_and_params       function(obj) -> TP     (Oscar's type_and_params)
//   save_object           procedure(s, obj): writes exactly one JSON value
//                         (the "data") at the current position  [needed to save]
//   load_type_and_params  function(s) -> params, cursor at the "_type" node;
//                         only needed if the generic LoadParams does not fit
//   load_object           function(s, params) -> obj, cursor at the "data"
//                         node                                  [needed to load]
//
// About "_instance": the type name says *what* the mathematical object is;
// the format itself is meant to be independent of the system that wrote the
// file.  "_instance" is a hint for the reading system *how* to rebuild the
// object (which of several possible representations was used), so that a
// round trip gives back exactly the object that was saved.  A system reads
// the instances it knows and should fall back to its default representation
// for all others.  In this package: the loader looks for a handler
// "name#instance" and falls back to the handler for "name" (decode_type).
// Handlers that save a particular Magma representation register under
// "name#instance" with instance set; they write the Magma category name:
//   Tuple#Tup, Set#SetIndx, MatElem#AlgMatElt, MatElem#ModMatRngElt,
//   MatSpace#AlgMat, AbsSimpleNumField#FldQuad, AbsSimpleNumField#FldCyc,
//   MPolyRing#RngMPol (polynomial rings with a monomial order other than lex)
// (plus FiniteField#FqField, which is Oscar's own instance).
// ---------------------------------------------------------------------------

import "Json.m": JsonParseDocument, JsonEscape, JsonWrite;

// Verbose flag for warnings (level 1 is set in Init.m; SetVerbose("MaRDI", 0)
// silences them)
declare verbose MaRDI, 2;

// Namespace written to "_ns". Files claim the Oscar format version whose
// conventions they follow (JSON booleans since 1.8.0).
// The namespaces written to "_ns" (see "Namespaces and profiles" below).
// Files in the Oscar namespace claim the Oscar format version whose
// conventions they follow (JSON booleans since 1.8.0).  Files in the Magma
// namespace carry the version of Magma that wrote them.
OSCAR_URL := "https://github.com/oscar-system/Oscar.jl";
OSCAR_FORMAT_VERSION := "1.9.0";     // Oscar encodings used for types tagged "Oscar"
OSCAR_LEGACY_VERSION := "1.8.0";     // Namespace := "Oscar": files for Oscar 1.8
MAGMA_URL := "https://magma.maths.usyd.edu.au/magma/";
MRDI_URL := "https://www.mardi4nfdi.de/mrdi";
MRDI_VERSION := "1.0.0";

// Handler record (see above).

HRF := recformat< key : MonStgElt, name : MonStgElt, instance : MonStgElt,
                  instance_system : MonStgElt, instance_mrdi_only : BoolElt, profile : MonStgElt, cats, match, uses_id : BoolElt, singleton : BoolElt,
                  type_and_params, save_object, load_type_and_params, load_object >;

// TP = "type and params", the Magma version of Oscar's TypeAndParams.
// It is what type_and_params(obj) returns and what save_type_and_params
// writes as the "_type" node.  key is the handler key; kind says what
// params is (with the JSON written for "_type"):
//   "none" : no parameters             -> "QQField"  or {"name":..., "_instance":...}
//   "obj"  : params is an object       -> {"name":..., "params": <uuid> or {"_type":...,"data":...}}
//            (e.g. the parent ring of an element)
//   "tp"   : params is another TP      -> {"name":"Vector", "params": <type of the entries>}
//   "list" : params is a List of TPs   -> {"name":"Tuple", "params": [<type>, <type>, ...]}
//   "dict" : params is a List of tuples <key, kind, value>, where kind is
//            "type" (value is a type name string, e.g. "MonomialOrdering"),
//            "tp", "obj" or "json" (value is a small JSON value, written as it is)
//                                      -> {"name":..., "params": {key: ..., ...}}
// Constructors: TPNone, TPObj, TPTp, TPList, TPDict below.
TPRF := recformat< key : MonStgElt, kind : MonStgElt, params >;

// LT = loaded type: the result of load_type_and_params (Oscar returns the
// pair (T, params)).  key is the handler key, params the loaded parameters
// (a ring, another LT, an Assoc of named parameters, ...) or false.
LTRF := recformat< key : MonStgElt, params >;

// Serializer state (Oscar's SerializerState):
//   refs     ordered list of UUIDs that have to be written to "_refs"
//   seen     the same as a set (Assoc UUID -> true)
//   pending  key for the next value (false = none), set by save_object(s, x : key)
//            for the handler, which then writes its value without a key
//   first    whether the next value is the first one in the current object/array
//            (no comma needed)
//   buf, chunks, done   output buffer: buf holds small pieces of text; when it
//            is full it is joined into one string that goes to the file, or
//            (without file) to chunks, which is joined into done in the same
//            way.  This keeps every append cheap and writing linear.
//   file     a File opened for writing, or false (write to the buffer)
declare type MaRDISerializerState;
declare attributes MaRDISerializerState: refs, seen, pending, first, buf, chunks, done, file;

// Deserializer state (Oscar's DeserializerState):
//   refs     the "_refs" node of the file (an Assoc UUID -> typed object), or false
//   obj      the JSON node under the cursor (Oscar's s.obj)
//   stack    List of the parent nodes of obj (load_node pushes, end_load_node pops)
declare type MaRDIDeserializerState;
//   root_ns  the "_ns" node of the file, or false (used for "_refs")
declare attributes MaRDIDeserializerState: refs, obj, stack, root_ns;

intrinsic Print(X::MaRDISerializerState)
{Print X}
  printf "MaRDI serialization state";
end intrinsic;

intrinsic Print(X::MaRDIDeserializerState)
{Print X}
  printf "MaRDI deserialization state";
end intrinsic;

// ---------------------------------------------------------------------------
// Global state of the session 
// Package files cannot assign to global variables, so the state lives in an
// environment created by NewEnv and is read/written with GlobalGet/GlobalSet:
//   handlers   Assoc profile -> (Assoc handler key -> handler record)
//   by_cat     Assoc profile -> (Assoc Magma category name -> [handler keys]),
//              used for saving
//   profiles   Assoc profile -> the profile it is based on ("" for none)
//   namespaces Assoc namespace name (the key in "_ns") -> profile
//   profile    the profile in use while a file is saved or loaded
//   foreign    "" or, while a node of an unknown namespace is loaded, the
//              names in its "_ns" (for messages)
//   id_to_obj  Assoc UUID -> object, for all objects saved or loaded by
//              reference in this session (Oscar's id_to_obj)
//   obj_refs   List of <object, UUID> for objects that cannot carry the
//              attribute mardi_uuid (the attribute is Oscar's obj_to_id)
//   cache      Assoc for small caches (initialized flag, canonical matrix
//              spaces, the group Z used for gradings, ...)
// ---------------------------------------------------------------------------

GlobalGet, GlobalSet := NewEnv(["handlers", "by_cat", "profiles", "namespaces", "profile",
                                "foreign", "id_to_obj", "obj_refs", "cache",
                                "default_ns", "write_mrdi"]);
GlobalSet("handlers", AssociativeArray());
GlobalSet("by_cat", AssociativeArray());
GlobalSet("profiles", AssociativeArray());
GlobalSet("namespaces", AssociativeArray());
GlobalSet("profile", "oscar");
GlobalSet("foreign", "");
GlobalSet("id_to_obj", AssociativeArray());
GlobalSet("obj_refs", [* *]);
GlobalSet("cache", AssociativeArray());
GlobalSet("default_ns", "");       // namespace of untagged types: "mrdi" or "" (Oscar 1.8)
GlobalSet("write_mrdi", true);     // write the mrdi namespace (false: files for Oscar 1.8)

// Returns true and the cached value, or false
function CacheGet(k)
  C := GlobalGet("cache");
  ok, v := IsDefined(C, k);
  if ok then
    return true, v;
  end if;
  return false, false;
end function;

procedure CacheSet(k, v)
  C := GlobalGet("cache");
  C[k] := v;
  GlobalSet("cache", C);
end procedure;

// ---------------------------------------------------------------------------
// Namespaces and profiles
//
// The "_ns" entry of a file names the system whose conventions define the
// type names and data in it, e.g. {"Oscar": [url, version]} or
// {"Magma": [url, version]}.  On the Magma side every namespace is served by
// a *profile*: a table of handlers.  A profile can be based on another one;
// a type name that the profile does not define itself is looked up in its
// base.  Right now:
//   profile "oscar"  namespace "Oscar": all handlers of this package
//   profile "magma"  namespace "Magma": based on "oscar", no handlers of its
//                    own yet, i.e. the Magma namespace uses Oscar's type
//                    names and encodings.  Magma-specific type names can be
//                    added later by registering handlers with profile := "magma".
// A shared namespace for basic objects (see the rosetta-stone spec) would be
// one more profile that "oscar" and "magma" are based on.
//
// A node with its own "_ns" (e.g. a typed object from another system inside
// a file) is read with the profile of that namespace; everything below it
// inherits it.
//
// Unknown namespaces: the namespace says whose conventions the file follows,
// but the encoding of each object is in the file itself.  So a file of an
// unknown namespace (or without "_ns") is not rejected: it is read with the
// conventions of the Magma namespace, after a warning (verbose flag MaRDI,
// SetVerbose("MaRDI", 0) silences it).  Loading works as far as the types
// and encodings agree; otherwise the error says that the file came from
// another namespace.
// ---------------------------------------------------------------------------

// Declare a profile, based on the profile base ("" for none)
procedure RegisterProfile(p, base)
  P := GlobalGet("profiles");
  P[p] := base;
  GlobalSet("profiles", P);
  H := GlobalGet("handlers");
  if not IsDefined(H, p) then
    H[p] := AssociativeArray();
    GlobalSet("handlers", H);
  end if;
  B := GlobalGet("by_cat");
  if not IsDefined(B, p) then
    B[p] := AssociativeArray();
    GlobalSet("by_cat", B);
  end if;
end procedure;

// The namespace name ns (a key of "_ns") is read and written with profile p
procedure RegisterNamespace(ns, p)
  N := GlobalGet("namespaces");
  N[ns] := p;
  GlobalSet("namespaces", N);
end procedure;

// True and the profile for the namespace name ns, or false
function ProfileOfNamespace(ns)
  ok, p := IsDefined(GlobalGet("namespaces"), ns);
  if ok then
    return true, p;
  end if;
  return false, "";
end function;

// The profile p followed by the profiles it is based on
function ProfileChain(p)
  P := GlobalGet("profiles");
  chain := [Parent("") | ];
  q := p;
  while q ne "" and q notin chain do
    Append(~chain, q);
    ok, b := IsDefined(P, q);
    if ok then
      q := b;
    else
      q := "";
    end if;
  end while;
  return chain;
end function;

// The profile in use, and switching it (returns the previous one)
function CurrentProfile()
  return GlobalGet("profile");
end function;

function SwitchProfile(p)
  old := GlobalGet("profile");
  GlobalSet("profile", p);
  return old;
end function;

// The profile used for a "_ns" node (false: no "_ns"): the first known
// namespace in order of preference (our own namespace "Magma" first).
// Returns the profile, a description of the namespace(s), and whether one
// was known; for unknown namespaces the profile of "Magma".
function ProfileForNamespaceNode(nsnode)
  if Type(nsnode) ne Assoc then
    return "magma", "(no namespace)", false;
  end if;
  names := Sort([k : k in Keys(nsnode)]);
  preferred := ["Magma", "Oscar"];
  for ns in preferred cat names do
    if ns in names then
      ok, p := ProfileOfNamespace(ns);
      if ok then
        return p, ns, true;
      end if;
    end if;
  end for;
  return "magma", Sprint(names), false;
end function;

// Read a node with the namespace node nsnode (false: none): switch the
// profile, warn (if warn) about an unknown namespace, and return what is
// needed to switch back with LeaveNamespace.
function EnterNamespace(nsnode, warn)
  p, label, known := ProfileForNamespaceNode(nsnode);
  old := <GlobalGet("profile"), GlobalGet("foreign")>;
  GlobalSet("profile", p);
  if known then
    GlobalSet("foreign", "");
  else
    GlobalSet("foreign", label);
    if warn then
      vprintf MaRDI, 1: "MaRDI warning: the namespace %o is not known; trying to load it with the conventions of the Magma namespace\n", label;
    end if;
  end if;
  return old;
end function;

procedure LeaveNamespace(old)
  GlobalSet("profile", old[1]);
  GlobalSet("foreign", old[2]);
end procedure;

// ---------------------------------------------------------------------------
// Handler registry
// ---------------------------------------------------------------------------

// Make handler h known for loading and for saving (under each of its Magma categories), in the
// profile h`profile ("oscar" if not set).  For uses_id handlers the
// categories get the attribute mardi_uuid, which stores the UUID of an object
// once it has been saved or loaded.
procedure register_serialization_type(h)
  p := "oscar";
  if assigned h`profile then
    p := h`profile;
  end if;
  if not IsDefined(GlobalGet("profiles"), p) then
    error "MaRDI: unknown profile " cat p;
  end if;
  HH := GlobalGet("handlers");
  H := HH[p];
  H[h`key] := h;
  HH[p] := H;
  GlobalSet("handlers", HH);
  if assigned h`cats then
    BB := GlobalGet("by_cat");
    B := BB[p];
    for C in h`cats do
      // categories can be given as Cat or (for names Magma may not know) as strings
      k := Type(C) eq MonStgElt select C else Sprint(C);
      ok, keys := IsDefined(B, k);
      if ok then
        Append(~keys, h`key);
      else
        keys := [h`key];
      end if;
      B[k] := keys;
      if h`uses_id and Type(C) ne MonStgElt then
        try
          AddAttribute(C, "mardi_uuid");
        catch e
          dummy := 0;
        end try;
      end if;
    end for;
    BB[p] := B;
    GlobalSet("by_cat", BB);
  end if;
end procedure;

// Register a handler of the profile "oscar" additionally under another key
// (e.g. "FiniteField" for the default instance "FiniteField#FqField").
procedure RegisterAlias(alias, key)
  HH := GlobalGet("handlers");
  H := HH["oscar"];
  H[alias] := H[key];
  HH["oscar"] := H;
  GlobalSet("handlers", HH);
end procedure;

// the handler registered under key k in the current profile or its bases
// (error if there is none)
function HandlerByKey(k)
  HH := GlobalGet("handlers");
  for p in ProfileChain(CurrentProfile()) do
    ok, h := IsDefined(HH[p], k);
    if ok then
      return h;
    end if;
  end for;
  error "MaRDI: unknown handler " cat k;
end function;

// ---------------------------------------------------------------------------
// The mrdi namespace
//
// Types agreed upon between the systems form the namespace "mrdi".  A file
// whose "_ns" lists "mrdi" writes them without a namespace tag; all other
// types carry a tag on the type node: {"name": "MatGroup", "_ns": "Oscar"}.
// The handlers are registered under Oscar's (1.8) type names; MrdiNames maps
// them to the mrdi names.  Types of namespaces other than mrdi, Oscar and
// Magma are loaded as associative arrays {"_type", "data", "_refs"} (see
// ForeignObject).
// ---------------------------------------------------------------------------

KNOWN_NAMESPACES := ["mrdi", "Oscar", "Magma"];
FOREIGN := "__foreign__";

// Assoc handler name -> mrdi type name
function MrdiNames()
  ok, A := CacheGet("mrdi_names");
  if ok then
    return A;
  end if;
  pairs := [
    <"Bool", "Boolean">, <"String", "String">, <"Symbol", "Symbol">,
    <"ZZRing", "Integers">, <"ZZRingElem", "Integer">,
    <"QQField", "Rationals">, <"QQFieldElem", "Rational">,
    <"Vector", "HomogeneousList">, <"Tuple", "InhomogeneousList">, <"Set", "Set">,
    <"FiniteField", "FiniteField">, <"FqFieldElem", "FiniteFieldElement">,
    <"MPolyRing", "PolynomialRing">, <"MPolyRingElem", "Polynomial">, <"PolyRing", "PolynomialRing">,
    <"MPolyIdeal", "PolynomialIdeal">,
    <"MPolyQuoRing", "PolynomialQuotientRing">, <"MPolyQuoRingElem", "PolynomialQuotientRingElement">,
    <"Dict", "Dictionary">, <"MatSpace", "MatrixSpace">, <"MatElem", "MatrixElement">,
    <"Nemo.ZZModRing", "IntegerResidueRing">, <"Nemo.zzModRing", "IntegerResidueRing">,
    <"ZZModRingElem", "IntegerResidueRingElement">, <"zzModRingElem", "IntegerResidueRingElement">,
    <"AbsSimpleNumField", "NumberField">, <"Hecke.RelSimpleNumField", "NumberField">,
    <"AbsSimpleNumFieldElem", "NumberFieldElement">, <"Hecke.RelSimpleNumFieldElem", "NumberFieldElement">,
    <"FracField", "FractionField">, <"FracElem", "FractionFieldElement">,
    <"PermGroup", "PermutationGroup">, <"PermGroupElem", "PermutationGroupElement">];
  A := AssociativeArray();
  B := AssociativeArray();      // mrdi name -> handler name (the first one)
  for p in pairs do
    A[p[1]] := p[2];
    if not IsDefined(B, p[2]) then
      B[p[2]] := p[1];
    end if;
  end for;
  CacheSet("mrdi_names", A);
  CacheSet("mrdi_to_handler", B);
  return A;
end function;

// Assoc mrdi type name -> handler name
function MrdiToHandler()
  dummy := MrdiNames();
  ok, B := CacheGet("mrdi_to_handler");
  return B;
end function;

// The handler name for the type name of the namespace ns ("": the namespace
// of untagged types).  mrdi names are mapped, other names are handler names.
function ResolveName(name, ns)
  if ns in ["", "mrdi"] then
    ok, n := IsDefined(MrdiToHandler(), name);
    if ok and not IsDefined(GlobalGet("handlers")["oscar"], name) then
      return n;
    end if;
  end if;
  return name;
end function;

// The Magma entry of an "_instance" node: an Assoc system -> instance, or a
// string (the instance of the system that wrote the file); "" if none
function InstanceForMagma(inst)
  if Type(inst) eq Assoc then
    if IsDefined(inst, "Magma") then
      return inst["Magma"];
    end if;
    return "";
  elif Type(inst) eq MonStgElt then
    return inst;
  end if;
  return "";
end function;

// handler for a type name and _instance ("" if none): in each profile of the
// chain first "name#inst", then the default handler for name.  Returns false
// if there is neither.  ns is the namespace of the type name ("": untagged).
function TryDecodeType(name, inst : ns := "")
  nm := ResolveName(name, ns);
  HH := GlobalGet("handlers");
  for p in ProfileChain(CurrentProfile()) do
    H := HH[p];
    if inst ne "" then
      ok, h := IsDefined(H, nm cat "#" cat inst);
      if ok then
        return true, h;
      end if;
    end if;
    ok, h := IsDefined(H, nm);
    if ok then
      return true, h;
    end if;
  end for;
  return false, false;
end function;

// Oscar's decode_type: type name (+ instance) -> handler, or an error
function decode_type(name, inst : ns := "")
  ok, h := TryDecodeType(name, inst : ns := ns);
  if not ok then
    msg := "MaRDI: loading the type '" cat name cat "'";
    if inst ne "" then
      msg cat:= " (instance '" cat inst cat "')";
    end if;
    msg cat:= " is not supported";
    if GlobalGet("foreign") ne "" then
      msg cat:= " (the data comes from the namespace " cat GlobalGet("foreign") cat
                ", which this package does not know)";
    end if;
    error msg;
  end if;
  return h;
end function;

// The handler used to save obj: in each profile of the chain, the first
// handler registered for the category of obj whose match function accepts
// obj.  (Magma maps of all kinds are looked up under "Map".)
function HandlerFor(obj)
  BB := GlobalGet("by_cat");
  HH := GlobalGet("handlers");
  T := Sprint(Type(obj));
  for p in ProfileChain(CurrentProfile()) do
    B := BB[p];
    ok, keys := IsDefined(B, T);
    if not ok and ISA(Type(obj), Map) then
      ok, keys := IsDefined(B, "Map");
    end if;
    if ok then
      H := HH[p];
      for k in keys do
        h := H[k];
        if not assigned h`match then
          return h;
        end if;
        m := h`match;
        if m(obj) then
          return h;
        end if;
      end for;
    end if;
  end for;
  error "MaRDI: saving objects of type " cat T cat " is not supported";
end function;

// ---------------------------------------------------------------------------
// Type parameter constructors (k is the handler key)
// ---------------------------------------------------------------------------

function TPNone(k)
  return rec< TPRF | key := k, kind := "none" >;
end function;

function TPObj(k, obj)
  return rec< TPRF | key := k, kind := "obj", params := obj >;
end function;

function TPTp(k, tp)
  return rec< TPRF | key := k, kind := "tp", params := tp >;
end function;

function TPList(k, L)
  return rec< TPRF | key := k, kind := "list", params := L >;
end function;

function TPDict(k, L)
  return rec< TPRF | key := k, kind := "dict", params := L >;
end function;

// The TP of obj, by default without parameters
function type_and_params(obj)
  h := HandlerFor(obj);
  if not assigned h`type_and_params then
    return TPNone(h`key);
  end if;
  f := h`type_and_params;
  return f(obj);
end function;

// Same object? (cmpeq never raises an error; for structures such as rings
// it is identity or mathematical equality, both are fine for references)
function SameObject(a, b)
  if Type(a) ne Type(b) then
    return false;
  end if;
  return a cmpeq b;
end function;

// Whether two TPs describe the same type with the same parameters (used to
// decide whether all entries of a container have the same type.
function TPEqual(t1, t2)
  if t1`key ne t2`key or t1`kind ne t2`kind then
    return false;
  end if;
  k := t1`kind;
  if k eq "none" then
    return true;
  elif k eq "obj" then
    return SameObject(t1`params, t2`params);
  elif k eq "tp" then
    return TPEqual(t1`params, t2`params);
  elif k eq "list" then
    if #t1`params ne #t2`params then
      return false;
    end if;
    return forall{i : i in [1..#t1`params] | TPEqual(t1`params[i], t2`params[i])};
  else
    if #t1`params ne #t2`params then
      return false;
    end if;
    for i in [1..#t1`params] do
      a := t1`params[i];
      b := t2`params[i];
      if a[1] ne b[1] or a[2] ne b[2] then
        return false;
      end if;
      if a[2] eq "type" and a[3] ne b[3] then
        return false;
      elif a[2] eq "tp" and not TPEqual(a[3], b[3]) then
        return false;
      elif a[2] eq "obj" and not SameObject(a[3], b[3]) then
        return false;
      elif a[2] eq "pairs" then
        if #a[3] ne #b[3] or exists{j : j in [1..#a[3]] |
            a[3][j][1] ne b[3][j][1] or not TPEqual(a[3][j][2], b[3][j][2])} then
          return false;
        end if;
      end if;
    end for;
    return true;
  end if;
end function;

// ---------------------------------------------------------------------------
// References.  Objects of uses_id types are written once to "_refs" and
// everywhere else replaced by their UUID.  The UUID of an object is kept for
// the whole session, so that several files can refer to the same object.
// ---------------------------------------------------------------------------

// the UUID of obj if it has one: true, uuid (or false, "")
function GetUUID(obj)
  try
    if assigned obj`mardi_uuid then
      return true, obj`mardi_uuid;
    end if;
    return false, "";
  catch e
    dummy := 0;
  end try;
  for t in GlobalGet("obj_refs") do
    if SameObject(t[1], obj) then
      return true, t[2];
    end if;
  end for;
  return false, "";
end function;

// remember u as the UUID of obj
procedure SetUUID(obj, u)
  try
    obj`mardi_uuid := u;
  catch e
    L := GlobalGet("obj_refs");
    Append(~L, <obj, u>);
    GlobalSet("obj_refs", L);
  end try;
end procedure;

// remember obj as the object with UUID u
procedure RegisterID(u, obj)
  D := GlobalGet("id_to_obj");
  D[u] := obj;
  GlobalSet("id_to_obj", D);
end procedure;

// the UUID of obj, creating one if necessary
function UUIDOf(obj)
  ok, u := GetUUID(obj);
  if not ok then
    u := MaRDIUUID4();
    SetUUID(obj, u);
  end if;
  D := GlobalGet("id_to_obj");
  if not IsDefined(D, u) then
    RegisterID(u, obj);
  end if;
  return u;
end function;

// Returns the UUID of obj and records that obj has to
// be written to "_refs" of the current file
function save_as_ref(s, obj)
  u := UUIDOf(obj);
  S := s`seen;
  if not IsDefined(S, u) then
    S[u] := true;
    s`seen := S;
    R := s`refs;
    Append(~R, u);
    s`refs := R;
  end if;
  return u;
end function;

// ---------------------------------------------------------------------------
// Writer backend.  Only the functions in this section produce JSON text;
// handlers use the cursor functions of the next section.
// ---------------------------------------------------------------------------

// Pieces per buffer level (64, written inline below)

// Join a sequence of strings ("" for the empty sequence)
function JoinStrings(L)
  if #L eq 0 then
    return "";
  end if;
  return &cat L;
end function;

// Append the text t to the output
procedure EmitText(s, t)
  b := s`buf;
  Append(~b, t);
  if #b lt 64 then
    s`buf := b;
    return;
  end if;
  piece := JoinStrings(b);
  s`buf := [Parent("") | ];
  if Type(s`file) ne BoolElt then
    Put(s`file, piece);
    return;
  end if;
  c := s`chunks;
  Append(~c, piece);
  if #c ge 64 then
    piece := JoinStrings(c);
    c := [Parent("") | ];
    d := s`done;
    Append(~d, piece);
    s`done := d;
  end if;
  s`chunks := c;
end procedure;

// Write everything that is still buffered; returns the text written so far
// if there is no file (and "" otherwise)
function FinishOutput(s)
  piece := JoinStrings(s`buf);
  s`buf := [Parent("") | ];
  if Type(s`file) ne BoolElt then
    Put(s`file, piece);
    Flush(s`file);
    return "";
  end if;
  return JoinStrings(s`done) cat JoinStrings(s`chunks) cat piece;
end function;

// Start a new value: comma if needed, then "key": if there is a key.  The
// key is the argument, or else the pending key set by save_object.
procedure BeginValue(s, key)
  if not s`first then
    EmitText(s, ",");
  end if;
  s`first := false;
  k := key;
  if Type(k) ne MonStgElt then
    k := s`pending;
  end if;
  s`pending := false;
  if Type(k) eq MonStgElt then
    EmitText(s, "\"" cat JsonEscape(k) cat "\":");
  end if;
end procedure;

// ---------------------------------------------------------------------------
// Saving: cursor API 
// ---------------------------------------------------------------------------

forward save_typed_object;
forward SaveTypedObjectFields;

// A fresh serializer state, writing to the File F
// or (F = false) to a string returned by FinishOutput
function serializer_open(F)
  s := New(MaRDISerializerState);
  s`refs := [];
  s`seen := AssociativeArray();
  s`pending := false;
  s`first := true;
  s`buf := [Parent("") | ];
  s`chunks := [Parent("") | ];
  s`done := [Parent("") | ];
  s`file := F;
  return s;
end function;

// begin_dict_node opens a JSON
// object (under key, if given), end_dict_node closes it
procedure begin_dict_node(s : key := false)
  BeginValue(s, key);
  EmitText(s, "{");
  s`first := true;
end procedure;

procedure end_dict_node(s)
  EmitText(s, "}");
  s`first := false;
end procedure;

// Oscar's save_data_array(s, key) do ... end
procedure begin_array_node(s : key := false)
  BeginValue(s, key);
  EmitText(s, "[");
  s`first := true;
end procedure;

procedure end_array_node(s)
  EmitText(s, "]");
  s`first := false;
end procedure;

// save_data_basic: a scalar.  Strings are written as JSON strings,
// integers as JSON numbers if their absolute value is below 2^53 and as
// decimal strings otherwise (always strings for Oscar 1.8), booleans as
// true/false, MaRDINull() as null.
procedure save_data_basic(s, x : key := false)
  BeginValue(s, key);
  T := Type(x);
  if T eq MonStgElt then
    EmitText(s, "\"" cat JsonEscape(x) cat "\"");
  elif T eq RngIntElt then
    if GlobalGet("write_mrdi") and Abs(x) lt 2^53 then
      EmitText(s, IntegerToString(x));
    else
      EmitText(s, "\"" cat IntegerToString(x) cat "\"");
    end if;
  elif T eq BoolElt then
    EmitText(s, x select "true" else "false");
  elif T eq JsonNull then
    EmitText(s, "null");
  else
    error "MaRDI: save_data_basic cannot write a value of type " cat Sprint(T);
  end if;
end procedure;

// Write a (small) JSON value given as Magma value (Assoc, List, SeqEnum,
// string, ...; see Json.m) as it is, e.g. the fixed "_ns" node.
procedure SaveJsonValue(s, v : key := false)
  BeginValue(s, key);
  pieces := [];
  JsonWrite(v, ~pieces);
  EmitText(s, JoinStrings(pieces));
end procedure;

// Whether the file being written uses the mrdi namespace (false: a file for Oscar 1.8)
function WriteMrdi()
  return GlobalGet("write_mrdi");
end function;

// The type name written for the handler name, and the namespace tag ("" for none)
function WrittenTypeName(name)
  if not GlobalGet("write_mrdi") then
    return name, "";
  end if;
  ok, m := IsDefined(MrdiNames(), name);
  if ok then
    return m, "";
  end if;
  return name, "Oscar";
end function;

// The instance of the handler h ("" for none) and the system it belongs to
function HandlerInstance(h)
  if not assigned h`instance then
    return "", "";
  end if;
  if assigned h`instance_mrdi_only and h`instance_mrdi_only and not GlobalGet("write_mrdi") then
    return "", "";
  end if;
  sys := "Magma";
  if assigned h`instance_system then
    sys := h`instance_system;
  end if;
  return h`instance, sys;
end function;

// "name", "_ns" and "_instance" of a type node, into the current JSON object
procedure SaveTypeNameFields(s, name, inst, sys)
  n, ns := WrittenTypeName(name);
  save_data_basic(s, n : key := "name");
  if ns ne "" then
    save_data_basic(s, ns : key := "_ns");
  end if;
  if inst ne "" then
    if GlobalGet("write_mrdi") then
      // the instance is given per system
      begin_dict_node(s : key := "_instance");
      save_data_basic(s, inst : key := sys);
      end_dict_node(s);
    else
      save_data_basic(s, inst : key := "_instance");
    end if;
  end if;
end procedure;

// A type without params: its name, or {"name", "_ns", "_instance"}
procedure SaveTypeName(s, name, inst, sys : key := false)
  n, ns := WrittenTypeName(name);
  if ns eq "" and inst eq "" then
    save_data_basic(s, n : key := key);
    return;
  end if;
  begin_dict_node(s : key := key);
  SaveTypeNameFields(s, name, inst, sys);
  end_dict_node(s);
end procedure;

// save_type_and_params(s, tp, key): the "_type" node for the TP tp
// (see TPRF for the possible shapes)
procedure save_type_and_params(s, tp : key := false)
  h := HandlerByKey(tp`key);
  inst, sys := HandlerInstance(h);
  if tp`kind eq "none" then
    SaveTypeName(s, h`name, inst, sys : key := key);
    return;
  end if;
  begin_dict_node(s : key := key);
  SaveTypeNameFields(s, h`name, inst, sys);
  k := tp`kind;
  if k eq "none" then
    dummy := 0;
  elif k eq "obj" then
    save_typed_object(s, tp`params : key := "params");
  elif k eq "tp" then
    save_type_and_params(s, tp`params : key := "params");
  elif k eq "list" then
    begin_array_node(s : key := "params");
    for t in tp`params do
      save_type_and_params(s, t);
    end for;
    end_array_node(s);
  elif k eq "dict" then
    begin_dict_node(s : key := "params");
    for e in tp`params do
      if e[2] eq "type" then
        SaveTypeName(s, e[3], "", "" : key := e[1]);
      elif e[2] eq "tp" then
        save_type_and_params(s, e[3] : key := e[1]);
      elif e[2] eq "obj" then
        save_typed_object(s, e[3] : key := e[1]);
      elif e[2] eq "json" then
        SaveJsonValue(s, e[3] : key := e[1]);
      elif e[2] eq "pairs" then
        // [key, type] pairs, as the per-key value types of a Dict
        begin_array_node(s : key := e[1]);
        for kt in e[3] do
          begin_array_node(s);
          save_data_basic(s, kt[1]);
          save_type_and_params(s, kt[2]);
          end_array_node(s);
        end for;
        end_array_node(s);
      else
        error "MaRDI: internal error, unknown parameter kind " cat e[2];
      end if;
    end for;
    end_dict_node(s);
  else
    error "MaRDI: internal error, unknown type parameter kind " cat k;
  end if;
  end_dict_node(s);
end procedure;

// save_object(s, x, key): the data of x (no "_type") under key.
// Singletons (ZZ, QQ, nothing) have no data; inside containers Oscar writes
// null for them.
procedure save_object(s, x : key := false)
  h := HandlerFor(x);
  if not assigned h`save_object then
    save_data_basic(s, MaRDINull() : key := key);
    return;
  end if;
  if Type(key) ne BoolElt then
    s`pending := key;
  end if;
  f := h`save_object;
  f(s, x);
end procedure;

// The "_type" and "data" entries of x, written into the current JSON object.  
// Singletons only have "_type".
procedure SaveTypedObjectFields(s, x)
  h := HandlerFor(x);
  if h`singleton then
    inst, sys := HandlerInstance(h);
    SaveTypeName(s, h`name, inst, sys : key := "_type");
    return;
  end if;
  tp := TPNone(h`key);
  if assigned h`type_and_params then
    g := h`type_and_params;
    tp := g(x);
  end if;
  save_type_and_params(s, tp : key := "_type");
  s`pending := "data";
  f := h`save_object;
  f(s, x);
end procedure;

// save_typed_object(s, x, key): the UUID for uses_id objects (which
// then go to "_refs"), otherwise {"_type": ..., "data": ...}.  Used for type
// parameters and wherever an object is written together with its type.
procedure save_typed_object(s, x : key := false)
  h := HandlerFor(x);
  if h`uses_id then
    save_data_basic(s, save_as_ref(s, x) : key := key);
    return;
  end if;
  begin_dict_node(s : key := key);
  SaveTypedObjectFields(s, x);
  end_dict_node(s);
end procedure;

// Entries of containers (vectors, tuples, ...): the UUID for uses_id types,
// the data otherwise.  The type of the entries is in the "_type" node of
// the container.  (Oscar does this inside the save_object of containers.)
procedure SaveEntry(s, x : key := false)
  h := HandlerFor(x);
  if h`uses_id then
    save_data_basic(s, save_as_ref(s, x) : key := key);
  else
    save_object(s, x : key := key);
  end if;
end procedure;

// handle_refs: write "_refs": {UUID: typed object, ...}.  Saving a
// referenced object can reference further objects, which are appended to
// s`refs, so the loop runs until the list does not grow any more.  Each UUID
// is written once (s`seen).
procedure handle_refs(s)
  if #s`refs eq 0 then
    return;
  end if;
  begin_dict_node(s : key := "_refs");
  i := 1;
  while i le #s`refs do
    u := s`refs[i];
    D := GlobalGet("id_to_obj");
    begin_dict_node(s : key := u);
    SaveTypedObjectFields(s, D[u]);
    end_dict_node(s);
    i +:= 1;
  end while;
  end_dict_node(s);
end procedure;

// The version of the running Magma, e.g. "2.28-3"
function MagmaVersionString()
  try
    a, b, c := GetVersion();
    return IntegerToString(a) cat "." cat IntegerToString(b) cat "-" cat IntegerToString(c);
  catch e
    dummy := 0;
  end try;
  return "unknown";
end function;

// The "_ns" node for the namespace name ns
function NamespaceNode(ns)
  N := AssociativeArray();
  if ns eq "Oscar" then
    N["Oscar"] := [OSCAR_URL, OSCAR_LEGACY_VERSION];
  elif ns eq "Magma" then
    N["mrdi"] := [MRDI_URL, MRDI_VERSION];
    N["Oscar"] := [OSCAR_URL, OSCAR_FORMAT_VERSION];
    N["Magma"] := [MAGMA_URL, MagmaVersionString()];
  else
    error "MaRDI: writing files in the namespace " cat ns cat " is not supported";
  end if;
  return N;
end function;

// The root is a typed object with "_ns", for uses_id
// objects also "id", and "_refs" if needed.  ns is the namespace written to
// "_ns" ("Magma" or "Oscar"); the handlers of its profile are used.  Writes
// to the File F, or returns the file content as string if F is false.
function SaveRoot(obj, F, ns)
  ok, p := ProfileOfNamespace(ns);
  if not ok then
    error "MaRDI: unknown namespace " cat ns;
  end if;
  old := SwitchProfile(p);
  old_write := GlobalGet("write_mrdi");
  GlobalSet("write_mrdi", ns ne "Oscar");
  s := serializer_open(F);
  begin_dict_node(s);
  SaveJsonValue(s, NamespaceNode(ns) : key := "_ns");
  SaveTypedObjectFields(s, obj);
  h := HandlerFor(obj);
  if h`uses_id then
    save_data_basic(s, UUIDOf(obj) : key := "id");
  end if;
  handle_refs(s);
  end_dict_node(s);
  str := FinishOutput(s);
  dummy := SwitchProfile(old);
  GlobalSet("write_mrdi", old_write);
  return str;
end function;

// ---------------------------------------------------------------------------
// Loading: cursor API (Oscar's load_node, load_array_node, ...).  The
// backend is the parse tree of Json.m; s`obj is the node under the cursor.
// ---------------------------------------------------------------------------

forward load_typed_object;
forward load_type_and_params;
forward LoadParams;
forward IsTypeNode;

// Whether a loaded type has parameters (false stands for "none")
function HasParams(p)
  return not (Type(p) eq BoolElt);
end function;

// The JSON value under the cursor (meant for scalars and small nodes)
function NodeValue(s)
  return s`obj;
end function;

// Whether the object under the cursor has the key
function haskey(s, key)
  return Type(s`obj) eq Assoc and IsDefined(s`obj, key);
end function;

// The keys of the object under the cursor
function NodeKeys(s)
  if Type(s`obj) ne Assoc then
    error "MaRDI: expected a JSON object, got " cat Sprint(s`obj);
  end if;
  return [k : k in Keys(s`obj)];
end function;

// Number of entries of the array (or object) under the cursor
function NodeLength(s)
  if Type(s`obj) eq List or Type(s`obj) eq Assoc then
    return #s`obj;
  end if;
  error "MaRDI: expected a JSON array, got " cat Sprint(s`obj);
end function;

// load_node enters the child key of
// the node under the cursor (a string for objects, 1, 2, ... for arrays),
// end_load_node goes back to the parent.
procedure load_node(s, key)
  o := s`obj;
  if Type(key) eq RngIntElt then
    if Type(o) ne List or key lt 1 or key gt #o then
      error "MaRDI: no array entry " cat IntegerToString(key) cat " in " cat Sprint(o);
    end if;
    c := o[key];
  else
    if Type(o) ne Assoc then
      error "MaRDI: expected a JSON object with key " cat key cat ", got " cat Sprint(o);
    end if;
    ok, c := IsDefined(o, key);
    if not ok then
      error "MaRDI: missing key " cat key;
    end if;
  end if;
  st := s`stack;
  Append(~st, o);
  s`stack := st;
  s`obj := c;
end procedure;

procedure end_load_node(s)
  st := s`stack;
  s`obj := st[#st];
  Prune(~st);
  s`stack := st;
end procedure;

// Enters the array key (or, without key,
// stays at the current node) and returns its length; entries are then read
// with load_node(s, i).  Close with end_load_node(s) if a key was given.
function load_array_node(s : key := false)
  if Type(key) ne BoolElt then
    load_node(s, key);
  end if;
  if Type(s`obj) ne List then
    error "MaRDI: expected a JSON array, got " cat Sprint(s`obj);
  end if;
  return #s`obj;
end function;

// The scalar value of the child key: load_node + NodeValue + end_load_node
function LoadNodeValue(s, key)
  load_node(s, key);
  v := s`obj;
  end_load_node(s);
  return v;
end function;

// Run the loader at another node (the root of an entry of "_refs") and
// come back: the cursor is saved and restored.
function LoadAtNode(s, node)
  o := s`obj;
  st := s`stack;
  s`obj := node;
  s`stack := [* *];
  old := EnterNamespace(s`root_ns, false);   // "_refs" belong to the root namespace
  x := load_typed_object(s);
  LeaveNamespace(old);
  s`obj := o;
  s`stack := st;
  return x;
end function;

// The object with UUID u.  Objects loaded or saved
// earlier in the session are reused; otherwise the object is loaded from
// the "_refs" node of the file.
function load_ref(s, u)
  D := GlobalGet("id_to_obj");
  ok, obj := IsDefined(D, u);
  if ok then
    return obj;
  end if;
  if Type(s`refs) ne Assoc or not IsDefined(s`refs, u) then
    error "MaRDI: reference " cat u cat " is neither contained in the file nor loaded before";
  end if;
  obj := LoadAtNode(s, s`refs[u]);
  RegisterID(u, obj);
  SetUUID(obj, u);
  return obj;
end function;

// Generic interpretation of the "params" node under the cursor (Oscar does
// the same in the generic load_type_and_params):
//   UUID string          -> the referenced object (e.g. the parent ring)
//   other string         -> a loaded type if it is a known type name
//                           ("Base.Int", ...), the string itself otherwise
//                           (e.g. "MonomialOrdering", or a number "3")
//   {"_type":...}        -> the typed object (e.g. {"_type":"QQField"})
//   {"name":...}         -> a loaded type (parameters of containers)
//   other object         -> Assoc key -> interpreted value (named params)
//   array                -> List of interpreted values (Tuple)
// Handlers whose parameters cannot be read like this provide their own
// load_type_and_params (e.g. Dict, NamedTuple, MultiDimArray).
function LoadParams(s : key := false)
  if Type(key) ne BoolElt then
    load_node(s, key);
    x := LoadParams(s);
    end_load_node(s);
    return x;
  end if;
  p := s`obj;
  T := Type(p);
  if T eq MonStgElt then
    if MaRDIIsUUID(p) then
      return load_ref(s, p);
    end if;
    ok, h := TryDecodeType(p, "");
    if ok then
      return load_type_and_params(s);
    end if;
    return p;   // e.g. "MonomialOrdering" or a number like "3"
  elif T eq Assoc then
    if IsDefined(p, "_type") then
      return load_typed_object(s);
    end if;
    if IsTypeNode(p) then
      ns := "";
      if IsDefined(p, "_ns") and Type(p["_ns"]) eq MonStgElt then
        ns := p["_ns"];
      end if;
      ok, h := TryDecodeType(p["name"], "" : ns := ns);
      if ok or (ns ne "" and ns notin KNOWN_NAMESPACES) then
        return load_type_and_params(s);
      end if;
      return p["name"];     // a type used only as a parameter, e.g. Base.Int
    end if;
    A := AssociativeArray();
    for k in Keys(p) do
      A[k] := LoadParams(s : key := k);
    end for;
    return A;
  elif T eq List then
    L := [* *];
    for i in [1..#p] do
      load_node(s, i);
      Append(~L, LoadParams(s));
      end_load_node(s);
    end for;
    return L;
  end if;
  error "MaRDI: cannot interpret type parameter " cat Sprint(p);
end function;

// Whether the Assoc p is a type {"name", "params", "_ns", "_instance"} (and
// not, e.g., the per-key value types of a Dict written by Oscar 1.8)
function IsTypeNode(p)
  if not IsDefined(p, "name") or Type(p["name"]) ne MonStgElt then
    return false;
  end if;
  if not forall{k : k in Keys(p) | k in ["name", "params", "_ns", "_instance"]} then
    return false;
  end if;
  ok, h := TryDecodeType(p["name"], "");
  return #Keys(p) gt 1 or ok;
end function;

// An object of a namespace this package does not know: an Assoc with its
// "_type" and "data" (if has_data) as in the file, and the entries of
// "_refs" it uses
function ForeignObject(s, type_node, has_data, data)
  A := AssociativeArray();
  A["_type"] := type_node;
  todo := [* type_node *];
  if has_data then
    A["data"] := data;
    Append(~todo, data);
  end if;
  refs := AssociativeArray();
  while #todo gt 0 do
    x := todo[#todo];
    Prune(~todo);
    if Type(x) eq Assoc then
      for k in Keys(x) do
        Append(~todo, x[k]);
      end for;
    elif Type(x) eq List then
      for y in x do
        Append(~todo, y);
      end for;
    elif Type(x) eq MonStgElt and MaRDIIsUUID(x) and Type(s`refs) eq Assoc then
      if IsDefined(s`refs, x) and not IsDefined(refs, x) then
        refs[x] := s`refs[x];
        Append(~todo, refs[x]);
      end if;
    end if;
  end while;
  if #Keys(refs) gt 0 then
    A["_refs"] := refs;
  end if;
  return A;
end function;

// load_object of the handler FOREIGN: the cursor is at the data
function load_object_foreign(s, type_node)
  return ForeignObject(s, type_node, true, s`obj);
end function;

// decode_type + load_type_and_params: the "_type" node under the
// cursor (or under key) -> LT
function load_type_and_params(s : key := false)
  if Type(key) ne BoolElt then
    load_node(s, key);
    x := load_type_and_params(s);
    end_load_node(s);
    return x;
  end if;
  t := s`obj;
  if Type(t) eq MonStgElt then
    h := decode_type(t, "");
    return rec< LTRF | key := h`key, params := false >;
  end if;
  if Type(t) ne Assoc or not IsDefined(t, "name") then
    error "MaRDI: invalid type description " cat Sprint(t);
  end if;
  ns := "";
  if IsDefined(t, "_ns") and Type(t["_ns"]) eq MonStgElt then
    ns := t["_ns"];
    if ns notin KNOWN_NAMESPACES then
      return rec< LTRF | key := FOREIGN, params := t >;
    end if;
  end if;
  inst := "";
  if IsDefined(t, "_instance") then
    inst := InstanceForMagma(t["_instance"]);
  end if;
  h := decode_type(t["name"], inst : ns := ns);
  ltp := rec< LTRF | key := h`key, params := false >;
  if assigned h`load_type_and_params then
    f := h`load_type_and_params;
    ltp`params := f(s);
  elif IsDefined(t, "params") then
    ltp`params := LoadParams(s : key := "params");
  end if;
  return ltp;
end function;

// The object of type ltp whose data
// is the node under the cursor (or under key).  For uses_id types the node
// may be a UUID (entries of containers).
function load_object(s, ltp : key := false)
  if Type(key) ne BoolElt then
    load_node(s, key);
    x := load_object(s, ltp);
    end_load_node(s);
    return x;
  end if;
  h := HandlerByKey(ltp`key);
  d := s`obj;
  if h`uses_id and Type(d) eq MonStgElt and MaRDIIsUUID(d) then
    return load_ref(s, d);
  end if;
  f := h`load_object;
  return f(s, ltp`params);
end function;

// The node {"_type": ..., "data": ...}
// (or a UUID) under the cursor (or under key).  Singletons have no "data";
// their load_object does not look at the cursor.
function load_typed_object(s : key := false)
  if Type(key) ne BoolElt then
    load_node(s, key);
    x := load_typed_object(s);
    end_load_node(s);
    return x;
  end if;
  node := s`obj;
  if Type(node) eq MonStgElt and MaRDIIsUUID(node) then
    return load_ref(s, node);
  end if;
  if Type(node) ne Assoc or not IsDefined(node, "_type") then
    error "MaRDI: expected a typed object, got " cat Sprint(node);
  end if;
  // A node with its own namespace is read with the profile of that namespace;
  // a node of namespaces that are not known is loaded as an Assoc
  switched := IsDefined(node, "_ns");
  if switched then
    nsnode := node["_ns"];
    if Type(nsnode) ne Assoc or not exists{ns : ns in KNOWN_NAMESPACES | IsDefined(nsnode, ns)} then
      if IsDefined(node, "data") then
        A := ForeignObject(s, node["_type"], true, node["data"]);
      else
        A := ForeignObject(s, node["_type"], false, false);
      end if;
      A["_ns"] := nsnode;
      return A;
    end if;
    old := EnterNamespace(nsnode, true);
  end if;
  ltp := load_type_and_params(s : key := "_type");
  if ltp`key eq FOREIGN and IsDefined(node, "data") then
    x := ForeignObject(s, ltp`params, true, node["data"]);
  elif ltp`key eq FOREIGN then
    x := ForeignObject(s, ltp`params, false, false);
  elif IsDefined(node, "data") then
    x := load_object(s, ltp : key := "data");
  else
    x := load_object(s, ltp);
  end if;
  if switched then
    LeaveNamespace(old);
  end if;
  return x;
end function;

// The LT of the elements of R together with R as
// params), e.g. to load the coefficients of a polynomial over R.  The
// handler is found through a sample element (zero).
function ElemTypeAndParams(R)
  try
    z := Zero(R);
  catch e
    z := R ! 0;
  end try;
  h := HandlerFor(z);
  return rec< LTRF | key := h`key, params := R >;
end function;

// A fresh deserializer state for a parsed file,
// with the cursor at the root
function deserializer_open(root)
  s := New(MaRDIDeserializerState);
  s`refs := false;
  if IsDefined(root, "_refs") then
    s`refs := root["_refs"];
  end if;
  s`obj := root;
  s`stack := [* *];
  s`root_ns := false;
  if IsDefined(root, "_ns") then
    s`root_ns := root["_ns"];
  end if;
  return s;
end function;

// The object stored in the file content str.  If the file
// has an "id" that was loaded or saved before in this session, the known
// object is returned.
function LoadRoot(str)
  root := JsonParseDocument(str);
  if Type(root) ne Assoc then
    error "MaRDI: the file does not contain a JSON object";
  end if;
  if IsDefined(root, "id") then
    D := GlobalGet("id_to_obj");
    ok, obj := IsDefined(D, root["id"]);
    if ok then
      return obj;
    end if;
  end if;
  s := deserializer_open(root);
  // The namespace of the root is entered by load_typed_object (it has "_ns"
  // like every typed object with its own namespace).  A file that lists none
  // of the namespaces mrdi, Oscar, Magma is loaded as an Assoc, after a warning.
  nsnode := IsDefined(root, "_ns") select root["_ns"] else false;
  if Type(nsnode) ne Assoc or not exists{ns : ns in KNOWN_NAMESPACES | IsDefined(nsnode, ns)} then
    vprintf MaRDI, 1: "MaRDI warning: the file uses none of the namespaces mrdi, Oscar, Magma; it is loaded as an associative array\n";
    return root;
  end if;
  old_default := GlobalGet("default_ns");
  GlobalSet("default_ns", IsDefined(nsnode, "mrdi") select "mrdi" else "");
  try
    obj := load_typed_object(s);
  catch e
    GlobalSet("default_ns", old_default);
    error e;
  end try;
  GlobalSet("default_ns", old_default);
  if IsDefined(root, "id") then
    RegisterID(root["id"], obj);
    SetUUID(obj, root["id"]);
  end if;
  return obj;
end function;

// ---------------------------------------------------------------------------
// Small helpers shared by the handler files
// ---------------------------------------------------------------------------

// Data of integers: Oscar writes strings ("-17"); JSON numbers are accepted
function ParseInteger(d)
  T := Type(d);
  if T eq RngIntElt then
    return d;
  elif T eq MonStgElt then
    s := d;
    sign := 1;
    if #s gt 0 and s[1] eq "-" then
      sign := -1;
      s := Substring(s, 2, #s - 1);
    elif #s gt 0 and s[1] eq "+" then
      s := Substring(s, 2, #s - 1);
    end if;
    return sign * StringToInteger(s);
  elif T eq FldRatElt and Denominator(d) eq 1 then
    return Numerator(d);
  end if;
  error "MaRDI: expected an integer, got " cat Sprint(d);
end function;

// Data of rationals: "a//b", "a/b" or "a"
function ParseRational(d)
  T := Type(d);
  if T eq RngIntElt or T eq FldRatElt then
    return Rationals() ! d;
  elif T eq MonStgElt then
    k := Index(d, "//");
    if k gt 0 then
      return ParseInteger(Substring(d, 1, k - 1)) / ParseInteger(Substring(d, k + 2, #d - k - 1));
    end if;
    k := Index(d, "/");
    if k gt 0 then
      return ParseInteger(Substring(d, 1, k - 1)) / ParseInteger(Substring(d, k + 1, #d - k));
    end if;
    return Rationals() ! ParseInteger(d);
  end if;
  error "MaRDI: expected a rational number, got " cat Sprint(d);
end function;

// Booleans: JSON true/false or the strings of older files
function ParseBool(d)
  if Type(d) eq BoolElt then
    return d;
  elif Type(d) eq MonStgElt and d eq "true" then
    return true;
  elif Type(d) eq MonStgElt and d eq "false" then
    return false;
  end if;
  error "MaRDI: expected a boolean, got " cat Sprint(d);
end function;

// a SeqEnum if Magma finds a common universe, the List otherwise
function ListToSequence(L)
  if #L eq 0 then
    return [];
  end if;
  try
    S := [L[i] : i in [1..#L]];
    return S;
  catch e
    dummy := 0;
  end try;
  return L;
end function;

// Data of rationals as Oscar writes them: "num//den", or "num" if the
// denominator is 1
function RationalString(x)
  q := Rationals() ! x;
  if Denominator(q) eq 1 then
    return IntegerToString(Numerator(q));
  end if;
  return IntegerToString(Numerator(q)) cat "//" cat IntegerToString(Denominator(q));
end function;
