// Save Magma objects of all supported types, load them back and compare, in
// the default format (the mrdi namespace) and as files for Oscar 1.8
// (Namespace := "Oscar").  The files are kept in tests/magma_files and
// tests/magma_files_oscar18, so that they can be checked with Oscar
// afterwards (tests/load_magma_files.jl).  Run from the package directory:
//     magma -b tests/test_roundtrip.m
AttachSpec("spec");
SetColumns(0);
outdir := "tests/magma_files/";
outdir18 := "tests/magma_files_oscar18/";
System("mkdir -p " cat outdir cat " " cat outdir18);

Q := Rationals();
Z := Integers();
P<x> := PolynomialRing(Q);
Py<y> := PolynomialRing(Z);
R<a,b,c> := PolynomialRing(Q, 3);
S<s,t> := PolynomialRing(R, 2);
F7 := GF(7);
F<w> := GF(13, 5);
Ft<T> := PolynomialRing(F);
L<z> := ext< F | T^2 - w >;
K<al> := NumberField(x^3 - 2);
Kx<X> := PolynomialRing(K);
L2<be> := NumberField(X^2 - al);
NS := NumberField([x^2 - 2, x^2 - 3] : Abs := true);   // non-simple
Tw := NumberField([x^2 - 2, x^2 - 3]);                // tower Q(sqrt 3)(sqrt 2)
K5 := QuadraticField(5);
K7 := CyclotomicField(7);
I := ideal< R | a^2 - b, c >;
Rgr<ga,gb,gc> := PolynomialRing(Q, 3, "grevlex");     // monomial order kept via _instance
F3 := FreeAbelianGroup(3);
Qr := quo< R | a^2 - b, c >;
G<u,v> := PolynomialRing(Q, [1, 2]);
RR := RealField(30);
CC<i> := ComplexField(30);
Gr := Graph< 4 | {1, 2}, {2, 3}, {3, 1}, {3, 4} >;
Dg := Digraph< 3 | [1, 2], [2, 3], [3, 1] >;
S2<p1,p2,p3> := PolynomialRing(Q, 3);
Q2 := quo< S2 | p1 - p2 >;
FR := FieldOfFractions(R);
FU<tt> := FunctionField(Q);
F7m<z1,z2> := FunctionField(GF(7), 2);
Pd := pAdicField(7, 20);
MG := MatrixGroup< 2, Q | [0, -1, 1, 0], [1, 1, 0, 1] >;
A1 := AssociativeArray(); A1["a"] := 1; A1["b"] := 2;
A2 := AssociativeArray(); A2["a"] := 1; A2["b"] := "x"; A2["c"] := 1/2;
A3 := AssociativeArray(); A3[1] := "a"; A3[2] := "b";
A4 := AssociativeArray(); A4[1/2] := 3/4; A4[2/3] := Q ! 1;
A5 := AssociativeArray(); A5["p"] := x^2 + 1; A5["q"] := x - 3;

objs := [*
  < "int", 42 >,
  < "bigint", -2^100 >,
  < "qq", -3/5 >,
  < "qq_int", Q ! 5 >,
  < "bool", true >,
  < "nothing", MaRDINull() >,
  < "string", "a \"quoted\" string\nwith newline and a backslash \\" >,
  < "ZZ_ring", Z >,
  < "QQ_field", Q >,
  < "vec_int", [1, 2, 3] >,
  < "vec_empty", [Z | ] >,
  < "vec_qq", [1/2, 3] >,
  < "vec_string", ["a", "b", ",", "]"] >,
  < "vec_bool", [true, false] >,
  < "vec_vec", [[1, 2], [3]] >,
  < "tuple", < 1, "a", 1/2 > >,
  < "list", [* 1, "a", 1/2, x^2 *] >,
  < "set", {1, 2, 3} >,
  < "dict_str", A1 >,
  < "dict_str_any", A2 >,
  < "dict_int", A3 >,
  < "dict_qq", A4 >,
  < "dict_poly", A5 >,
  < "polyring", P >,
  < "poly", x^4 - 32*x + 12/5 >,
  < "poly_zero", P ! 0 >,
  < "poly_zz", 3*y^2 - 1 >,
  < "mpolyring", R >,
  < "mpoly", a^2*b - 3/2*c + 1 >,
  < "mpoly_over_mpoly", a*s + b*t^2 >,
  < "vec_poly", [x^2, x + 1] >,
  < "tuple_ring_poly", < R, a + b > >,
  < "gf7", F7 >,
  < "gf7_elt", F7 ! 3 >,
  < "gf13_5", F >,
  < "gf13_5_elt", w^7 + 1 >,
  < "ff_rel", L >,
  < "ff_rel_elt", z + w >,
  < "poly_ff", T^3 + w*T + 1 >,
  < "matelem_qq", Matrix(Q, 2, 3, [1, 2, 3, 4, 5, 6]) >,
  < "matelem_square", Matrix(Z, 2, 2, [1, 2, 3, 4]) >,
  < "matelem_poly", Matrix(R, 2, 2, [a, b, 0, c]) >,
  < "matelem_empty", ZeroMatrix(Q, 0, 3) >,
  < "matelem_square_space", RMatrixSpace(Q, 2, 2) ! [1, 2, 3, 4] >,
  < "matalgebra", MatrixAlgebra(Q, 3) >,
  < "indexed_set", {@ 3, 1, 2 @} >,
  < "matspace", RMatrixSpace(Z, 2, 3) >,
  < "vec_mat", [Matrix(Z, 1, 2, [1, 2]), Matrix(Z, 1, 2, [3, 4])] >,
  < "matelem_ff", Matrix(F, 2, 2, [w, 1, 0, w^2]) >,
  < "nf", K >,
  < "nf_elt", al^2 + 1/3 >,
  < "relnf", L2 >,
  < "relnf_elt", be*al + 1 >,
  < "nsnf", NS >,
  < "nsnf_elt", NS.1*NS.2 + 1 >,
  < "tower", Tw >,
  < "tower_elt", Tw.1*BaseField(Tw).1 + 1 >,
  < "quadfield_elt", K5.1 + 1 >,
  < "cyclo_elt", K7.1^3 - 2 >,
  < "zmod_elt", Integers(12) ! 5 >,
  < "zmod_big_elt", Integers(2^70) ! 5 >,
  < "ideal", I >,
  < "quoring", Qr >,
  < "quoring_elt", Qr.1^3 + Qr.2 >,
  < "gradedring", G >,
  < "graded_elt", u^2 + v >,
  < "abgroup", AbelianGroup([2, 0]) >,
  < "abgroup_quo", quo< F3 | 2*F3.1 + 4*F3.2, 6*F3.2 > >,
  < "abgroup_free", FreeAbelianGroup(2) >,
  < "ring_grevlex", Rgr >,
  < "poly_grevlex", ga^2*gb - gc^3 >,
  < "ring_glex", PolynomialRing(Q, 2, "glex") >,
  < "ring_elim", PolynomialRing(Q, 4, "elim", 2) >,
  < "ideal_grevlex", ideal< Rgr | ga^2 - gb, gc > >,
  < "real", RR ! 1/3 >,
  < "real_pi", Pi(RealField(50)) >,
  < "real_neg", RR ! (-5/2) >,
  < "complex", (1 + 2*i) / 3 >,
  < "permgroup", Sym(4) >,
  < "permgroup2", PermutationGroup< 5 | (1,2,3), (4,5) > >,
  < "permgroup_elt", Sym(5) ! (1,3,2)(4,5) >,
  < "vec_perm", [Sym(4) | (1,2), (1,2,3,4)] >,
  < "matgroup", MG >,
  < "matgroup_elt", MG.1 * MG.2 >,
  < "matgroup_gl", GL(2, GF(5)) >,
  < "matgroup_gl_elt", GL(2, GF(5)) ! [2, 0, 0, 1] >,
  < "ringmap", hom< R -> S2 | [p1*p2, p3^2 - 1, p1] > >,
  < "ringmap_quo", hom< R -> Q2 | [Q2.1, Q2.3, Q2.2] > >,
  < "fracfield", FR >,
  < "fracelt", (FR ! (a^2 + b)) / (FR ! (a - c)) >,
  < "ratfun_uni", (tt^2 + 1) / (tt - 2) >,
  < "ratfun_ff", (z1 + 3*z2) / (z1*z2) >,
  < "padicfield", Pd >,
  < "padic_elt", Pd ! (3/49 + 7^5) >,
  < "graph", Gr >,
  < "digraph", Dg >
*];

load "tests/compare.m";

npass := 0;
failures := [];
for o in objs do
  name := o[1];
  obj := o[2];
  file := outdir cat name cat ".mrdi";
  ok := false;
  msg := "";
  try
    // the default format (mrdi namespace), kept for tests/load_magma_files.jl
    MaRDISave(file, obj);
    MaRDIResetState();
    new := MaRDILoad(file);
    ok := same(obj, new);
    if not ok then
      msg := "loaded " cat Sprint(new);
    elif Type(new) ne Type(obj) then
      // _instance should give back exactly the Magma representation
      ok := false;
      msg := "loaded as " cat Sprint(Type(new)) cat " instead of " cat Sprint(Type(obj));
    end if;
    // the same as a file for Oscar 1.8
    if ok then
      file18 := outdir18 cat name cat ".mrdi";
      MaRDISave(file18, obj : Namespace := "Oscar");
      MaRDIResetState();
      new := MaRDILoad(file18);
      if not same(obj, new) or Type(new) ne Type(obj) then
        ok := false;
        msg := "Oscar 1.8 format: loaded " cat Sprint(new);
      end if;
    end if;
  catch e
    msg := "error: " cat Sprint(e`Object);
  end try;
  if ok then
    npass +:= 1;
    printf "ok    %o\n", name;
  else
    Append(~failures, name);
    printf "FAIL  %o  %o\n", name, msg;
  end if;
end for;
printf "\n%o of %o round trips succeeded.\n", npass, #objs;
if #failures gt 0 then
  printf "Failures: %o\n", failures;
end if;
quit;
