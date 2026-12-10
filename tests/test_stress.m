// Stress test: edge cases (empty containers, huge numbers, deep towers of
// fields, odd names, ...). Each object is saved, loaded back and compared.
// The files are kept in tests/magma_stress (check them with
//     julia tests/load_magma_files.jl magma_stress).
// Run from the package directory:   magma -b tests/test_stress.m
AttachSpec("spec");
SetColumns(0);
outdir := "tests/magma_stress/";
outdir18 := "tests/magma_stress_oscar18/";
System("mkdir -p " cat outdir cat " " cat outdir18);
load "tests/compare.m";

Q := Rationals();
Z := Integers();
P<x> := PolynomialRing(Q);
R<a,b,c> := PolynomialRing(Q, 3);

// --- tower of finite fields -> fraction field -> polynomial ring -> matrix
F5 := GF(5);
F5t<t> := PolynomialRing(F5);
F125<w> := ext< F5 | t^3 + 3*t + 3 >;
F125y<y> := PolynomialRing(F125);
F15625<v> := ext< F125 | y^2 - w >;
Pv<s1,s2> := PolynomialRing(F15625, 2);
Fr := FieldOfFractions(Pv);
Sf<u1,u2> := PolynomialRing(Fr, 2);
Mf := Matrix(Sf, 2, 2, [u1 * (Fr ! s1) / (Fr ! (s2 + v)), u2^2 + w,
                        0, (Fr ! v) / (Fr ! (s1^3 - s2)) * u1 * u2]);

// --- tower of number fields -> fraction field -> polynomial ring -> matrix
K<al> := NumberField(x^3 - 2);
Ky<z> := PolynomialRing(K);
L<be> := NumberField(z^2 - al);
Lt<tt> := PolynomialRing(L);
FrL := FieldOfFractions(Lt);
SL<pp,qq> := PolynomialRing(FrL, 2);
ML := Matrix(SL, 2, 2, [pp * (FrL ! tt) / (FrL ! (tt^2 + be)), qq,
                        FrL ! (al * be), pp^3 - qq]);
L3<ga> := NumberField(PolynomialRing(L) ! [-be, 0, 0, 1]);   // third level: ga^3 = be

// --- exotic coefficient rings
Qr := quo< R | a^2 - b, c >;
PQ<X,Y> := PolynomialRing(Qr, 2);
Zn := Integers(2^80 + 13);
PZ<Z1> := PolynomialRing(Zn);
Pp<P1> := PolynomialRing(pAdicField(3, 30));
PR<RX> := PolynomialRing(RealField(40));

// --- misc
F2 := GF(2, 100);
K1 := NumberField(x - 3 : DoLinearExtension := true);
Kn := NumberField(3*x^2 - 5);
C60 := CyclotomicField(60);
Rn := PolynomialRing(Q, 3);
AssignNames(~Rn, ["x_1'", "y[2]", "$z"]);
A1 := AssociativeArray(); A1["name"] := 1; A1["_type"] := "x"; A1["params"] := 1/2; A1[""] := true;
A2 := AssociativeArray(); A2[2^70] := "big"; A2[-1] := "neg";
A3 := AssociativeArray(); A3["inner"] := A1; A3["other"] := AssociativeArray();
E3 := [[Z | 1]]; Remove(~E3, 1);       // empty sequence of sequences
G<g1,g2> := PolynomialRing(Q, [1, 1000]);
MGL := MatrixGroup< 2, L | [be, 0, 0, 1/be], [1, al, 0, 1] >;
S5 := Sym(5);

objs := [*
  // empty things
  < "empty_vec_int", [Z | ] >,
  < "empty_vec_poly", [R | ] >,
  < "empty_vec_string", [Parent("") | ] >,
  < "empty_vec_bool", [Booleans() | ] >,
  < "empty_vec_vec", [[Z | ], [Z | 1], [Z | ]] >,
  < "nested_empty", [[[Z | 1]], [[Z | ]], E3] >,
  < "empty_set", {Q | } >,
  < "empty_assoc", AssociativeArray() >,
  < "empty_list", [* *] >,
  < "empty_string", "" >,
  < "mat_0x0", ZeroMatrix(Q, 0, 0) >,
  < "mat_3x0", ZeroMatrix(Z, 3, 0) >,
  < "mat_0x3", ZeroMatrix(GF(7), 0, 3) >,
  < "zero_ideal", ideal< R | [R | ] > >,
  < "zero_mpoly", R ! 0 >,
  < "zero_int", 0 >,
  < "zero_rat", Q ! 0 >,
  < "neg_one", -1 >,
  < "one_by_one", Matrix(Q, 1, 1, [-7/3]) >,
  < "list_with_nulls", [* MaRDINull(), 1, MaRDINull() *] >,
  < "list_with_singletons", [* Z, Q, 5 *] >,
  // large data
  < "huge_int", 2^4000 - 1 >,
  < "huge_rational", -10^500 / 7 >,
  < "big_prime_field_elt", GF(2^127 - 1) ! 2^100 >,
  < "gf2_100_elt", F2.1^12345 + 1 >,
  < "sparse_poly", x^10000 - 3*x^5000 + 1 >,
  < "dense_mpoly", (a + b + c + 1)^20 >,
  < "long_vector", [1..20000] >,
  < "big_matrix", Matrix(Z, 40, 40, [i^j - j : j in [1..40], i in [1..40]]) >,
  // towers
  < "tower_ff_matrix", Mf >,
  < "tower_nf_matrix", ML >,
  < "tower_nf_ringmap", hom< R -> SL | [pp, qq, pp*qq + (FrL ! be)] > >,
  < "tower_nf3_elt", ga^2 + be*ga + al >,
  < "tower_nf3_poly", PolynomialRing(L3) ! [ga, be, al, 1] >,
  < "matgroup_nf_tower", MGL >,
  < "matgroup_nf_tower_elt", MGL.1 * MGL.2 >,
  // exotic coefficient rings
  < "poly_over_quotient", Qr.1 * X^2 + Qr.2 * Y >,
  < "poly_over_Zn", (Zn ! 2^79) * Z1^3 + 5 >,
  < "matrix_over_Zn", Matrix(Zn, 2, 2, [1, 2, 3, -1]) >,
  < "poly_over_padic", 9*P1^2 + 1 >,
  < "poly_over_reals", Pi(RealField(40)) * RX^2 - 1/3 >,
  // number field edge cases
  < "nf_degree1_elt", K1.1 + 1 >,
  < "nf_nonmonic_elt", Kn.1^2 + Kn.1 >,
  < "cyclo60_elt", C60.1^7 - C60.1^3 + 1 >,
  < "nf_zero_elt", K ! 0 >,
  // strings, names, dictionaries, nesting
  < "unicode_string", "äöü ∑ ∞ 漢字 \t tab \\ backslash \"quote\" {}[],:" >,
  < "uuid_looking_string", "123e4567-e89b-42d3-a456-426614174000" >,
  < "uuid_looking_strings", ["123e4567-e89b-42d3-a456-426614174000", "x"] >,
  < "weird_names_ring", Rn >,
  < "dict_reserved_keys", A1 >,
  < "dict_bigint_keys", A2 >,
  < "dict_of_dicts", A3 >,
  < "nested_tuple", < 1, < 2, < "deep", < 1/3 > > >, [Z | ] > >,
  < "tuple_shared_refs", < R, a, Qr, Qr.1, [a, b], FieldOfFractions(R) > >,
  < "graded_big_weight", g1^1000 + g2 >,
  // groups and graphs
  < "trivial_permgroup", sub< Sym(3) | [Sym(3) | ] > >,
  < "identity_perm", Id(S5) >,
  < "permgroup_deg200", Sym(200) >,
  < "gl3_gf16", GL(3, GF(2, 4)) >,
  < "graph_isolated", Graph< 6 | {1, 2} > >,
  < "graph_no_edges", EmptyDigraph(4) >,
  // reals and p-adics
  < "real_zero", RealField(5) ! 0 >,
  < "real_huge", RealField(30) ! 10^1000 >,
  < "real_tiny", RealField(30) ! (-1 / 10^1000) >,
  < "real_200_digits", Pi(RealField(200)) >,
  < "complex_zero", ComplexField(30) ! 0 >,
  < "padic_zero", pAdicField(7, 20) ! 0 >,
  < "padic_unit_bigprec", pAdicField(2, 200) ! 3^100 >,
  < "frac_zero", FieldOfFractions(R) ! 0 >
*];

npass := 0;
failures := [];
for o in objs do
  name := o[1];
  obj := o[2];
  file := outdir cat name cat ".mrdi";
  ok := false;
  msg := "";
  t0 := Cputime();
  try
    // the default format (mrdi namespace), kept for tests/load_magma_files.jl
    MaRDISave(file, obj);
    t1 := Cputime(t0);
    MaRDIResetState();
    new := MaRDILoad(file);
    t2 := Cputime(t0) - t1;
    ok := same(obj, new);
    if not ok then
      msg := "loaded " cat Sprint(new);
    else
      // the same as a file for Oscar 1.8
      file18 := outdir18 cat name cat ".mrdi";
      MaRDISave(file18, obj : Namespace := "Oscar");
      MaRDIResetState();
      new := MaRDILoad(file18);
      ok := same(obj, new);
      if not ok then
        msg := "Oscar 1.8 format: loaded " cat Sprint(new);
      end if;
    end if;
  catch e
    t1 := Cputime(t0);
    t2 := 0;
    msg := "error: " cat Sprint(e`Object);
  end try;
  if ok then
    npass +:= 1;
    printf "ok    %o   (save %o s, load %o s)\n", name, t1, t2;
  else
    Append(~failures, name);
    printf "FAIL  %o  %o\n", name, msg;
  end if;
end for;
printf "\n%o of %o stress round trips succeeded.\n", npass, #objs;
if #failures gt 0 then
  printf "Failures: %o\n", failures;
end if;
quit;
