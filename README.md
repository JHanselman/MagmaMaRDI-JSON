# MagmaMaRDI-JSON v2

Save and load Magma objects in the MaRDI file format (`.mrdi`, JSON). Files are written in
the shared **mrdi namespace** (as on Oscar's branch `adv/mrdi-namespace`, the version of the
format we calibrate on), or for Oscar 1.8 on request.

```
AttachSpec("spec");
R<x,y> := PolynomialRing(Rationals(), 2);
MaRDISave("f.mrdi", x^2 - 3/2*y);                          // mrdi namespace (Oscar >= 1.9, Sage)
MaRDISave("g.mrdi", x^2 - 3/2*y : Namespace := "Oscar");   // a file for Oscar 1.8
f := MaRDILoad("f.mrdi");               // also .mrdi.gz
s := MaRDIToString([1, 2, 3]);  MaRDIFromString(s);
```

`save_mardi_json` / `load_mardi_json` from the first prototype still work.
`MaRDIResetState()` forgets the UUIDs of the session, and
`MaRDISupportedTypes()` lists the type names that can be loaded.

## Namespaces

The header `_ns` lists the namespaces a file uses (see the
[rosetta-stone spec](https://oscar-system.github.io/rosetta-stone-db_prototype/spec/core/namespaces-and-versions.html)).
This package writes
`{"mrdi": [".../mrdi", "1.0.0"], "Oscar": [".../Oscar.jl", "1.9.0"], "Magma": [".../magma/", "<Magma version>"]}`.

* Types of the **mrdi** namespace (agreed between the systems) are written without a tag:
  `Boolean, String, Symbol, Integers, Integer, Rationals, Rational, HomogeneousList,
  InhomogeneousList, Set, Dictionary, FiniteField, FiniteFieldElement, PolynomialRing,
  Polynomial, PolynomialIdeal, PolynomialQuotientRing(Element), MatrixSpace, MatrixElement,
  IntegerResidueRing(Element), NumberField(Element), FractionField(Element),
  PermutationGroup(Element)`. The handlers keep Oscar's (1.8) names; `MrdiNames` in `Core.m`
  maps them.
* All other types use Oscar's encodings and are tagged on the type node:
  `{"name": "PolyRing", "_ns": "Oscar", ...}`. The Magma namespace is reserved for
  Magma-only objects (or a different implementation); there are none yet.
* `_instance` is given per system: `{"_instance": {"Magma": "FldCyc"}}`. A reader uses its own
  entry and ignores the others; an instance given as a string is the writer's own (Oscar 1.8).
* Types of a namespace other than mrdi, Oscar, Magma (e.g. `{"name": "int", "_ns": "Sage"}`),
  and files listing none of these namespaces, are loaded as an associative array with the
  keys `"_type"`, `"data"`, `"_refs"` (the latter with a warning; `SetVerbose("MaRDI", 0)`
  silences it).
* Integers below 2^53 are written as JSON numbers, larger ones as strings.
* The per-key value types of an associative array whose values have different types are
  written as `"value_params": [[key, type], ...]`.

`Namespace := "Oscar"` writes the format of Oscar 1.8 (Oscar names, string integers, string
instances) with the header `{"Oscar": [..., "1.8.0"]}`.

Each namespace is served by a *profile* (a table of handlers): `oscar` (all handlers) and
`magma` (based on `oscar`, nothing of its own yet). A typed object with its own `_ns` inside a
file is read with that namespace's profile; `_refs` are read with the namespace of the file.

## Supported types

| Oscar type (`_type` name) | Magma | save | load |
|---|---|---|---|
| `Base.Int`, `Int8`…`UInt128`, `BigInt` | `RngIntElt` | – (written as `ZZRingElem`) | ✓ |
| `ZZRingElem`, `QQFieldElem` | `RngIntElt`, `FldRatElt` | ✓ | ✓ |
| `ZZRing`, `QQField` | `Integers()`, `Rationals()` | ✓ | ✓ |
| `Bool` | `BoolElt` | ✓ | ✓ (also old string encoding) |
| `Nothing` | `MaRDINull()` (`JsonNull`) | ✓ | ✓ |
| `String` | `MonStgElt` | ✓ | ✓ |
| `Symbol` | `MonStgElt` | – | ✓ |
| `Vector` (homogeneous list) | `SeqEnum` (empty ones need a universe) | ✓ | ✓ |
| `Tuple` (inhomogeneous list) | `List`, `Tup` | ✓ | ✓ (as `List`) |
| `Set` | `SetEnum` | ✓ | ✓ |
| `Dict` (all three encodings) | `Assoc` | ✓ | ✓ |
| `Matrix` (Julia matrix) | `Matrix(R, …)` or sequence of rows | – | ✓ |
| `MultiDimArray` | nested `SeqEnum` | – | ✓ |
| `NamedTuple` | `Assoc` name → value | – | ✓ |
| `PolyRing`, `PolyRingElem` | `RngUPol`, `RngUPolElt` | ✓ | ✓ |
| `MPolyRing`, `MPolyRingElem` | `RngMPol`, `RngMPolElt` (monomial order other than lex: `_instance` `RngMPol`) | ✓ | ✓ |
| `MPolyDecRing`, `MPolyDecRingElem` | graded `RngMPol` (Z-grading, positive weights) | ✓ | ✓ |
| `FinGenAbGroup` | `GrpAb` (by its defining relations) | ✓ | ✓ |
| `MPolyIdeal` | ideal of a `RngMPol` | ✓ | ✓ |
| `IdealGens` | ideal of a `RngMPol` with that monomial order (flags such as `is_gb` are dropped) | – | ✓ |
| `MPolyQuoRing`, `MPolyQuoRingElem` | `RngMPolRes`, `RngMPolResElt` | ✓ | ✓ |
| `MatSpace`, `MatElem` | `ModMatRng`, `ModMatFld`, `AlgMat` and their elements | ✓ | ✓ |
| `Nemo.ZZModRing`, `ZZModRingElem` (`Nemo.zzModRing`, `zzModRingElem`) | `RngIntRes`, `RngIntResElt` | ✓ | ✓ |
| `FiniteField` (`FqField`), `FqFieldElem` | `FldFin`, `FldFinElt` (also towers) | ✓ | ✓ |
| `FiniteField` (`fpField`, `FpField`), `fqPolyRepField` + elements | `FldFin` | – | ✓ |
| `AbsSimpleNumField`, `Hecke.RelSimpleNumField` + elements | `FldNum`, `FldQuad`, `FldCyc` | ✓ | ✓ |
| `AbsNonSimpleNumField`, `Hecke.RelNonSimpleNumField` + elements | non-simple `FldNum` | ✓ | ✓ |
| `ArbField`, `ArbFieldElem` | `FldRe`, `FldReElt` | ✓ | ✓ (radius is ignored) |
| `AcbField`, `AcbFieldElem` | `FldCom`, `FldComElt` | ✓ | ✓ |
| `Float64`, `Floats` | `RealField(17)` | – | ✓ |
| `Graph{Undirected}`, `Graph{Directed}` | `GrphUnd`, `GrphDir` | ✓ | ✓ |
| `PermGroup`, `PermGroupElem` | `GrpPerm`, `GrpPermElt` | ✓ | ✓ |
| `MatGroup`, `MatGroupElem` | `GrpMat`, `GrpMatElt` | ✓ | ✓ |
| `MPolyAnyMap` (no coefficient map) | `hom< R -> S \| images >` with `R` a `RngMPol` or `RngMPolRes` | ✓ | ✓ |
| `FracField`, `FracElem` | `FldFunRat` (`FieldOfFractions(R)`, `FunctionField(K, n)`) and its elements | ✓ | ✓ |
| `RationalFunctionField`, `RationalFunctionFieldElem` | `FldFunRat` | – (written as `FracField`) | ✓ |
| `PadicField`, `PadicFieldElem` | `FldPad`, `FldPadElt` (elements stored as rationals, as in Oscar) | ✓ | ✓ |

### Not (yet) supported

* **Modules**: Oscar has no serialization for `FreeMod`/`SubquoModule` (neither in this
  checkout nor on current `master`).
* **Matroids**: no Magma counterpart.
* **Polyhedra**: Oscar stores the polymake object (`polytope::Polytope<Rational>` JSON);
  mapping this to Magma's `TorPol` is possible (FACETS / VERTICES etc.) but not done yet.
* **Local rings** (`MPolyLocRing`): Magma's `LocalPolynomialRing` only localizes at the origin
  and its elements are polynomials, so only part of Oscar's data can be represented.
* Orders, ideals of orders and elliptic curves (in the first prototype) were dropped: Oscar
  has no serialization for them, so the files were not Oscar files.

### Monomial orderings

A Magma polynomial ring carries its monomial order; Oscar's `MPolyRing` does not. Rings with
Magma's default order `lex` are written as plain `MPolyRing`. Other rings are written with
`"_instance": "RngMPol"` and the order as Magma describes it (`MonomialOrder(R)`) in the data,
e.g. `{"symbols": ["x","y","z"], "ordering": ["grevlex"]}`; a system that does not know the
instance loads the ring without the order. `MPolyQuoRing` and `IdealGens` store Oscar's
`MonomialOrdering` data; there only `lex`, `deglex`, `degrevlex` (Magma: `lex`, `glex`,
`grevlex`) on all variables can be exchanged.

### Incompatibilities and Magma-specific choices

Things that cannot be represented naturally on one side are listed here instead of being
emulated:

* `IdealGens` (Oscar) has no Magma counterpart: it is loaded as the ideal of its generators in
  a ring with that order; the flags `is_gb`, `is_reduced`, `keep_ordering` are dropped.
* `MatGroupElem`: Oscar loads group elements without a membership test. Coercion into a Magma
  matrix group tests membership, which Magma cannot always do (e.g. infinite groups over Q);
  then the element is returned as an element of `GL(n, R)` instead of the group in the file.
* `FinGenAbGroup`: loaded as the quotient of the free abelian group by the stored relations;
  Magma may present the group on fewer generators than the file has.
* Julia's `nothing` has no Magma counterpart; it is loaded as `MaRDINull()` (the JSON null).
* Graded rings: only Z-gradings with positive weights exist in Magma.
* Reals: Oscar's balls have a radius, Magma's reals do not; the radius is ignored when loading.

## Design

* Everything that is saved or loaded is a natural Magma object. The package does not introduce
  Magma types just to mirror Oscar types; where Oscar has a concept Magma lacks (e.g.
  `IdealGens`), it is mapped to the nearest natural Magma object when loading, or not supported,
  and the difference is recorded here as an incompatibility.

* `Json.m`: linear-time JSON parser/writer with escapes (objects → `Assoc`, arrays → `List`).
* `Core.m`: the generic machinery, structured like Oscar's `src/Serialization/main.jl`.
  Functions with an Oscar counterpart carry Oscar's snake_case name
  (`save_typed_object`, `save_type_and_params`, `save_object`, `save_as_ref`, `handle_refs`,
  `load_typed_object`, `load_type_and_params`, `load_object`, `load_ref`, `decode_type`,
  `type_and_params`, `register_serialization_type`, `serializer_open`, `deserializer_open`);
  Magma-only helpers use CamelCase.
* Handlers use Oscar's cursor API, so they never see the JSON representation:
  * saving streams: `begin_dict_node(s : key := k)` … `end_dict_node(s)` and
    `begin_array_node` … `end_array_node` stand for Oscar's `save_data_dict(s, k) do … end` /
    `save_data_array` (Magma has no do-blocks); `save_data_basic`, `save_object`,
    `save_typed_object`, `save_type_and_params` all take an optional `key`. `MaRDISave` writes
    straight into the file through a small buffer.
  * loading moves a cursor: `load_node(s, k)` … `end_load_node(s)` (k a string or an array
    index 1, 2, …), `load_array_node(s : key)` returns the length, `haskey`, `NodeValue(s)`
    for scalars, `LoadNodeValue(s, k)`, and `load_object(s, T : key := k)`.
  * The backend behind this API (buffered writer, parse tree of `Json.m`) is the only code
    that touches JSON text; it can be replaced, e.g. by C code in the Magma kernel, without
    changing any handler. Like Oscar, loading parses the whole file first (`_refs` comes after
    `data`).
* One *handler* record per type name: name, `_instance`, Magma categories, `uses_id`, and the
  functions `type_and_params`, `save_object`, `load_object` (optionally
  `load_type_and_params`). The handler files are `Basic.m`, `Containers.m`, `Rings.m`,
  `Fields.m`, `Combinatorics.m`, `Groups.m`; per type the functions are called
  `type_and_params_<Type>`, `save_object_<Type>` (a procedure writing one value) and
  `load_object_<Type>(s, params)` (cursor at the data). The header of `Core.m`
  shows a complete example of adding a type.
* `Init.m` registers all handlers on first use of `MaRDISave`/`MaRDILoad`/... (Magma only runs
  the top-level code of a package file when the file is used, so registering at the top level
  is not reliable).
* `_instance` is a hint for the reading system how to rebuild an object (which representation
  was used), so that round trips are exact; the type name itself describes the mathematics. The
  loader looks for a handler `"name#instance"` and falls back to the default handler of `name`
  for instances it does not know. Magma writes its category name as instance where Magma has
  several representations: `Tuple`/`Tup`, `Set`/`SetIndx`, `MatElem`/`AlgMatElt` and
  `ModMatRngElt`, `MatSpace`/`AlgMat`, `AbsSimpleNumField`/`FldQuad` and `FldCyc`,
  `MPolyRing`/`RngMPol` (rings with a monomial order other than lex) (and
  `FiniteField`/`FqField` for Oscar). Oscar (1.8.0-DEV) does not yet fall back for instances it
  does not know, so it cannot load files that contain these until that is changed there.
* Element type parameters come from the parent / universe, so empty containers work.
* Matrices of the same shape over the same ring share one `MatSpace` reference.

## Tests

From this directory:
```
magma -b tests/test_load_oscar.m      # loads tests/oscar_files (written by Oscar 1.8.0-DEV)
magma -b tests/test_roundtrip.m       # Magma -> file -> Magma, writes tests/magma_files (mrdi)
                                      # and tests/magma_files_oscar18 (Oscar 1.8)
julia tests/load_magma_files.jl       # loads tests/magma_files with Oscar (branch adv/mrdi-namespace)

magma -b tests/test_load_oscar_stress.m   # edge cases written by Oscar (tests/oscar_stress)
magma -b tests/test_stress.m              # edge cases: Magma -> file -> Magma, writes tests/magma_stress
julia tests/load_magma_files.jl magma_stress

magma -b tests/test_namespaces.m          # mrdi/Oscar/Magma/unknown/nested namespaces
```
The round-trip and stress tests check every object in both formats: the mrdi file is kept in
`tests/magma_files` (`tests/magma_stress`), the Oscar 1.8 file in `tests/magma_files_oscar18`
(`tests/magma_stress_oscar18`).
The stress tests cover empty containers (vectors, sets, dictionaries, tuples, 0x0/3x0/0x3
matrices, zero ideal), huge numbers (2^4000, a field of size 2^127-1, GF(2^100), x^10000, a
1771-term polynomial, 20000-entry vector, 40x40 matrix), towers (matrices over polynomial rings
over fraction fields of polynomial rings over towers of finite fields / number fields), exotic
coefficient rings (quotient rings, Z/nZ, p-adics, reals), unicode and escape characters,
strings that look like UUIDs, dictionaries with keys such as "name"/"_type"/"", nested
tuples/vectors, shared references, trivial and large groups, graphs without edges.

## Cross-system tests

The repository [MaRDI4NFDI/mrdi-file-format](https://github.com/MaRDI4NFDI/mrdi-file-format)
checks that files written by one system load in every other one (Oscar, Macaulay2, Lean, Sage).
This package takes part as the system `magma`: its save and load scripts are the `.m` files under `cases/`. Magma cannot run on GitHub's runners, so the files it saves are stored in that repository (`stored/magma`, refreshed with `./roundtrip.sh store magma`) and loaded by the other systems in every CI run; the full set of edges runs locally, or in CI on a self-hosted runner with Magma.

## Issues found in Oscar while doing this

`oscar_decode_type_and_arbfield.patch` fixes the first two points below for Oscar 1.8; with
it, Oscar loads all files in `tests/magma_files_oscar18` and `tests/magma_stress_oscar18`.
Both are also fixed on the branch `jh/mrdi-namespace-compat` (against `adv/mrdi-namespace`).

* `decode_type` fails on an `_instance` it does not know (e.g. `Tuple#Tup`, `MatElem#AlgMatElt`,
  `AbsSimpleNumField#FldCyc` written by Magma): for type names with a single Julia type,
  `reverse_type_map[name]` is a `Type`, not a `Dict`, giving a `MethodError` in `get`; for
  names with several types an unknown instance raises an error. The patch falls back to the
  single type or to `"default"`.

* `ArbField` can't be loaded by Oscar itself: `save_object` writes the precision as a plain
  value (`"data": "64"`), but `load_object(s, ::Type{ArbField})` reads
  `load_object(s, Int64, :precision)`. As a result neither `ArbField` nor `ArbFieldElem` files
  load (also not Oscar's own). The Magma side writes the plain value, like Oscar's `save`,
  and accepts both forms. Fix in `src/Serialization/Fields.jl`:
  `prec = load_object(s, Int64)` (as for `AcbField`).
* A top-level `MonomialOrdering` can be saved but not loaded (its `load_object` needs the ring).
