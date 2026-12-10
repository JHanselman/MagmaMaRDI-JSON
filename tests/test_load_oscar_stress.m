// Load the edge-case files in tests/oscar_stress (written by Oscar 1.8.0-DEV)
// and check the results.  Run from the package directory:
//     magma -b tests/test_load_oscar_stress.m
AttachSpec("spec");
SetColumns(0);
dir := "tests/oscar_stress/";
Q := Rationals();
Z := Integers();

C := AssociativeArray();
C["empty_vec_poly"] := func< x | #x eq 0 >;
C["empty_vec_vec"] := func< x | #x eq 3 and #x[1] eq 0 and x[2] eq [1] and #x[3] eq 0 >;
C["empty_set"] := func< x | #x eq 0 >;
C["empty_dict"] := func< x | Type(x) eq Assoc and #Keys(x) eq 0 >;
C["empty_tuple"] := func< x | #x eq 0 >;
C["empty_string"] := func< x | x eq "" >;
C["mat_0x0"] := func< x | Nrows(x) eq 0 and Ncols(x) eq 0 >;
C["mat_3x0"] := func< x | Nrows(x) eq 3 and Ncols(x) eq 0 >;
C["mat_0x3"] := func< x | Nrows(x) eq 0 and Ncols(x) eq 3 and #BaseRing(x) eq 7 >;
C["zero_ideal"] := func< x | forall{g : g in Basis(x) | IsZero(g)} >;
C["zero_poly_mpoly"] := func< x | IsZero(x) >;
C["one_by_one"] := func< x | x[1, 1] eq -7/3 >;
C["huge_int"] := func< x | x eq 2^4000 - 1 >;
C["huge_rational"] := func< x | x eq -10^500 / 7 >;
C["big_prime_field_elt"] := func< x | #Parent(x) eq 2^127 - 1 and x eq 2^100 >;
C["gf2_100_elt"] := func< x | #Parent(x) eq 2^100 and x - 1 eq Parent(x).1^12345 >;
C["sparse_poly"] := func< x | Degree(x) eq 10000 and #[e : e in Coefficients(x) | e ne 0] eq 3 >;
C["dense_mpoly"] := func< x | #Terms(x) eq 1771 and Evaluate(x, [1, 1, 1]) eq 4^20 >;
C["long_vector"] := func< x | #x eq 20000 and x[20000] eq 20000 >;
C["big_matrix"] := func< x | Nrows(x) eq 40 and x[2, 3] eq 2^3 - 3 and x[40, 40] eq 40^40 - 40 >;
C["tower_ff_matrix"] := func< x | Nrows(x) eq 2 and IsZero(x[2, 1]) and Characteristic(BaseRing(x)) eq 5 >;
C["tower_nf_matrix"] := func< x | Nrows(x) eq 2 and x[1, 2] eq BaseRing(x).2 >;
C["tower_nf_ringmap"] := func< x | x(Domain(x).1) eq Codomain(x).1 and x(Domain(x).2) eq Codomain(x).2 >;
C["poly_over_quotient"] := func< x | Type(BaseRing(Parent(x))) eq RngMPolRes >;
C["poly_over_Zn"] := func< x | #BaseRing(Parent(x)) eq 2^80 + 13 >;
C["poly_over_padic"] := func< x | Prime(BaseRing(Parent(x))) eq 3 >;
C["matrix_over_Zn"] := func< x | x[2, 2] eq -1 >;
C["nf_degree1_elt"] := func< x | x eq Parent(x) ! 4 >;
C["nf_nonmonic_elt"] := func< x | x - Parent(x).1 eq 5/3 >;
C["cyclo60_elt"] := func< x | Degree(Parent(x)) eq 16 >;
C["nf_zero_elt"] := func< x | IsZero(x) >;
C["unicode_string"] := func< x | x eq "äöü ∑ ∞ 漢字 \t tab \\ backslash \"quote\" {}[],:" >;
C["uuid_looking_string"] := func< x | x eq "123e4567-e89b-42d3-a456-426614174000" >;
C["weird_names_ring"] := func< x | [Sprint(x.i) : i in [1..3]] eq ["x_1'", "y[2]", "$z"] >;
C["dict_reserved_keys"] := func< x | x["name"] eq 1 and x["_type"] eq "x" and x["params"] eq 1/2 and x[""] eq true >;
C["dict_bigint_keys"] := func< x | x[2^70] eq "big" and x[-1] eq "neg" >;
C["nested_tuple"] := func< x | x[2][2][1] eq "deep" and x[2][2][2][1] eq 1/3 and #x[3] eq 0 >;
C["nested_vec"] := func< x | x[1][1][1] eq 1 and #x[2][1] eq 0 and #x[3] eq 0 >;
C["tuple_shared_refs"] := func< x | Parent(x[2]) cmpeq x[1] and Parent(x[4]) cmpeq x[3] and Parent(x[5][1]) cmpeq x[1] >;
C["trivial_permgroup"] := func< x | #x eq 1 and Degree(x) eq 3 >;
C["identity_perm"] := func< x | IsIdentity(x) and Degree(Parent(x)) eq 5 >;
C["permgroup_deg200"] := func< x | #x eq Factorial(200) >;
C["matgroup_nf_tower"] := func< x | Degree(x) eq 2 and Ngens(x) eq 2 >;
C["graph_isolated"] := func< x | #VertexSet(x) eq 6 and #EdgeSet(x) eq 1 >;
C["graph_no_edges"] := func< x | #VertexSet(x) eq 4 and #EdgeSet(x) eq 0 >;
C["padic_zero"] := func< x | IsZero(x) >;
C["padic_unit_bigprec"] := func< x | x eq Parent(x) ! 3^100 >;
C["fraczero"] := func< x | IsZero(x) >;

names := Sort([k : k in Keys(C)]);
npass := 0;
failures := [];
for name in names do
  ok := false;
  msg := "";
  t0 := Cputime();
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
    printf "ok    %o   (%o s)\n", name, Cputime(t0);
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
