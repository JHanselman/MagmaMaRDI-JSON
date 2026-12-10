// Load the files in tests/oscar_files (written by Oscar 1.8.0-DEV) and check
// the results.  Run from the package directory:
//     magma -b tests/test_load_oscar.m
AttachSpec("spec");
SetColumns(0);
dir := "tests/oscar_files/";
Q := Rationals();
Z := Integers();

C := AssociativeArray();
C["int"] := func< x | x eq 42 >;
C["bigint"] := func< x | x eq 2^100 >;
C["zz"] := func< x | x eq -17 >;
C["qq"] := func< x | x eq -3/5 >;
C["qq_int"] := func< x | Type(x) eq FldRatElt and x eq 5 >;
C["ZZ_ring"] := func< x | x cmpeq Integers() >;
C["QQ_field"] := func< x | x cmpeq Rationals() >;
C["bool"] := func< x | x cmpeq true >;
C["nothing"] := func< x | Type(x) eq JsonNull >;
C["string"] := func< x | x eq "a \"quoted\" string\nwith newline" >;
C["symbol"] := func< x | x eq "abc" >;
C["vec_int"] := func< x | x eq [1, 2, 3] >;
C["vec_zz"] := func< x | x eq [1, 2, 3] >;
C["vec_zz_empty"] := func< x | #x eq 0 >;
C["vec_qq"] := func< x | x eq [1/2, 3] >;
C["vec_string"] := func< x | x eq ["a", "b"] >;
C["vec_vec"] := func< x | x[1] eq [1, 2] and x[2] eq [3] >;
C["tuple"] := func< x | #x eq 3 and x[1] eq 1 and x[2] eq "a" and x[3] eq 1/2 >;
C["set_zz"] := func< x | x eq {1, 2, 3} >;
C["dict_str"] := func< x | x["a"] eq 1 and x["b"] eq 2 >;
C["dict_str_any"] := func< x | x["a"] eq 1 and x["b"] eq "x" and x["c"] eq 1/2 >;
C["dict_zz"] := func< x | x[1] eq 1/2 and x[2] eq 3 >;
C["dict_int"] := func< x | x[1] eq "a" and x[2] eq "b" >;
C["matrix_julia"] := func< x | x eq Matrix(Z, 2, 2, [1, 2, 3, 4]) >;
C["multidim"] := func< x | x[1][1] eq [1, 5] and x[2][2] eq [4, 8] >;
C["namedtuple"] := func< x | x["a"] eq 1 and x["b"] eq "x" >;
C["polyring"] := func< x | Type(x) eq RngUPol and BaseRing(x) cmpeq Q >;
C["poly"] := func< x | Coefficients(x) eq [12/5, -32, 0, 0, 1] >;
C["poly_zero"] := func< x | IsZero(x) >;
C["poly_zz"] := func< x | BaseRing(Parent(x)) cmpeq Z and Coefficients(x) eq [-1, 0, 3] >;
C["mpolyring"] := func< x | Rank(x) eq 3 >;
C["mpoly"] := func< x | Evaluate(x, [1, 1, 1]) eq 1/2 and Evaluate(x, [2, 1, 0]) eq 5 >;
C["vec_poly"] := func< x | #x eq 2 and x[1] eq Parent(x[1]).1^2 >;
C["tuple_ring_poly"] := func< x | Parent(x[2]) cmpeq x[1] and x[2] eq x[1].1 + x[1].2 >;
C["gf7"] := func< x | #x eq 7 >;
C["gf7_elt"] := func< x | #Parent(x) eq 7 and x eq 3 >;
C["gf13_5"] := func< x | #x eq 13^5 >;
C["gf13_5_elt"] := func< x | x - 1 eq Parent(x).1^7 >;
C["ff_rel"] := func< x | #x eq 13^10 >;
C["ff_rel_elt"] := func< x | #Parent(x) eq 13^10 and x ne Parent(x).1 >;
C["fpfield"] := func< x | #x eq 11 >;
C["fpfield_elt"] := func< x | x eq 4 >;
C["fqpolyrep"] := func< x | #x eq 125 >;
C["fqpolyrep_elt"] := func< x | x eq Parent(x).1^2 + 1 >;
C["matelem_qq"] := func< x | x eq Matrix(Q, 2, 3, [1, 2, 3, 4, 5, 6]) >;
C["matelem_poly"] := func< x | Nrows(x) eq 2 and x[2][1] eq 0 and x[1][1] eq BaseRing(x).1 >;
C["matelem_empty"] := func< x | Nrows(x) eq 0 and Ncols(x) eq 3 >;
C["matspace"] := func< x | Nrows(Zero(x)) eq 2 and Ncols(Zero(x)) eq 3 >;
C["vec_mat"] := func< x | #x eq 2 and Eltseq(x[2]) eq [3, 4] >;
C["nf"] := func< x | Degree(x) eq 3 >;
C["nf_elt"] := func< x | (x - 1/3)^3 eq 4 >;
C["relnf"] := func< x | Degree(x) eq 2 >;
C["relnf_elt"] := func< x | (x - 1)^2 eq 2 >;
C["nsnf"] := func< x | Degree(x) eq 4 >;
C["nsnf_elt"] := func< x | (x - 1)^2 eq 6 >;
C["zmod"] := func< x | #x eq 12 >;
C["zmod_elt"] := func< x | x eq 5 and #Parent(x) eq 12 >;
C["ZZmod"] := func< x | #x eq 2^70 >;
C["ZZmod_elt"] := func< x | x eq 5 and #Parent(x) eq 2^70 >;
C["ideal"] := func< x | #Basis(x) eq 2 and Generic(x).3 in x >;
// IdealGens is loaded as the ideal of its generators in a ring with that order
C["idealgens"] := func< x | Type(x) eq RngMPol and #Basis(x) eq 2 and MonomialOrder(Generic(x))[1] eq "lex" >;
C["quoring"] := func< x | Type(x) eq RngMPolRes >;
C["quoring_elt"] := func< x | x eq Parent(x).1^3 + Parent(x).2 >;
C["gradedring"] := func< x | VariableWeights(x) eq [1, 2] >;
C["graded_elt"] := func< x | x eq Parent(x).1^2 + Parent(x).2 >;
C["arbfield"] := func< x | Type(x) eq FldRe >;
C["arb_elt"] := func< x | Abs(x - 1/3) lt 10^-15 >;
C["arb_half"] := func< x | x eq -1/2 >;
C["acbfield"] := func< x | Type(x) eq FldCom >;
C["acb_elt"] := func< x | Abs(x - (1 + 2 * Parent(x).1) / 3) lt 10^-15 >;
C["float"] := func< x | x eq 3/2 >;
C["float_small"] := func< x | Abs(x - 10^-20) lt 10^-30 >;
C["floats"] := func< x | Type(x) eq FldRe >;
C["graph_und"] := func< x | #VertexSet(x) eq 4 and #EdgeSet(x) eq 4 >;
C["graph_dir"] := func< x | #VertexSet(x) eq 3 and #EdgeSet(x) eq 3 >;

C["permgroup"] := func< x | #x eq 24 and Degree(x) eq 4 >;
C["permgroup2"] := func< x | #x eq 6 and Degree(x) eq 5 >;
C["permgroup_elt"] := func< x | Eltseq(x) eq [3, 1, 2, 5, 4] >;
C["vec_perm"] := func< x | #x eq 2 and Eltseq(x[1]) eq [2, 1, 3, 4] >;
C["matgroup"] := func< x | Degree(x) eq 2 and BaseRing(x) cmpeq Q and Ngens(x) eq 2 >;
C["matgroup_elt"] := func< x | Matrix(x) eq Matrix(Q, 2, 2, [0, -1, 1, 0]) >;
C["matgroup_gl"] := func< x | #x eq 480 >;
C["matgroup_gl_elt"] := func< x | Matrix(x) eq Matrix(GF(5), 2, 2, [2, 0, 0, 1]) >;
C["ringmap"] := func< x | x(Domain(x).1) eq Codomain(x).1 * Codomain(x).2 and x(Domain(x).2) eq Codomain(x).3^2 - 1 >;
C["ringmap_quo"] := func< x | Type(Codomain(x)) eq RngMPolRes and x(Domain(x).1) eq Codomain(x).2 >;
C["ringmap_nf_noncoeff"] := func< x | x(Domain(x).2) eq BaseRing(Codomain(x)).1 * Codomain(x).2 >;
C["fracfield"] := func< x | Type(x) eq FldFunRat and Rank(x) eq 2 >;
C["fracelt"] := func< x | x * (Parent(x).1 - Parent(x).2) eq Parent(x).1^2 + Parent(x).2 >;
C["fracfield_uni"] := func< x | Type(x) eq FldFunRat >;
C["fracelt_uni"] := func< x | x * (Parent(x).1^2 - 3) eq Parent(x).1 + 1 >;
C["ratfunfield"] := func< x | Type(x) eq FldFunRat >;
C["ratfunelt"] := func< x | x * (Parent(x).1 - 2) eq Parent(x).1^2 + 1 >;
C["ratfunfield2"] := func< x | Characteristic(x) eq 7 >;
C["ratfunelt2"] := func< x | x * Parent(x).1 * Parent(x).2 eq Parent(x).1 + 3 * Parent(x).2 >;
C["padicfield"] := func< x | Prime(x) eq 7 >;
C["padic_elt"] := func< x | x eq Parent(x) ! (3/49 + 7^5) >;

names := Sort([k : k in Keys(C)]);
npass := 0;
failures := [];
for name in names do
  ok := false;
  msg := "";
  try
    MaRDIResetState();
    x := MaRDILoad(dir cat name cat ".mrdi");
    chk := C[name];
    ok := chk(x);
    if not ok then
      msg := "unexpected value: " cat Sprint(x);
    end if;
  catch e
    ok := false;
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
printf "\n%o of %o files loaded correctly.\n", npass, #names;
if #failures gt 0 then
  printf "Failures: %o\n", failures;
end if;
quit;
