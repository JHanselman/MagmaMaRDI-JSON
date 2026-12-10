// Namespaces ("_ns"): the mrdi, Oscar and Magma namespaces, unknown
// namespaces (objects of them are loaded as associative arrays), instances,
// and nodes with their own namespace inside a file.
// Run from the package directory:
//     magma -b tests/test_namespaces.m
AttachSpec("spec");
SetColumns(0);

MAGMA := "\"Magma\": [\"https://magma.maths.usyd.edu.au/magma/\", \"2.28-3\"]";
OSCAR := "\"Oscar\": [\"https://github.com/oscar-system/Oscar.jl\", \"1.8.0\"]";
SAGE  := "\"Sage\": [\"https://www.sagemath.org\", \"10.4\"]";
PMK   := "\"polymake\": [\"https://polymake.org\", \"4.0\"]";
MRDI  := "\"mrdi\": [\"https://www.mardi4nfdi.de/mrdi\", \"1.0.0\"]";
MRDI_INT5 := "\"_type\": {\"name\": \"Integer\", \"params\": {\"_type\": \"Integers\"}}, \"data\": 5";
INT5  := "\"_type\": {\"name\": \"ZZRingElem\", \"params\": {\"_type\": \"ZZRing\"}}, \"data\": \"5\"";

// a file with the given _ns entries and body
function File(ns, body)
  return "{\"_ns\": {" cat ns cat "}, " cat body cat "}";
end function;

npass := 0;
nfail := 0;

// load str; expect the value x, or a result for which the function x returns
// true (expect_error = false), or an error whose message contains the string x
procedure Check(name, str, x, expect_error, ~npass, ~nfail)
  ok := false;
  msg := "";
  try
    MaRDIResetState();
    y := MaRDIFromString(str);
    if expect_error then
      msg := "no error, loaded " cat Sprint(y);
    elif Type(x) eq UserProgram then
      ok := x(y);
      if not ok then
        msg := "loaded " cat Sprint(y);
      end if;
    elif y cmpeq x then
      ok := true;
    else
      msg := "loaded " cat Sprint(y);
    end if;
  catch e
    if expect_error and Index(e`Object, x) gt 0 then
      ok := true;
    else
      msg := "error: " cat e`Object;
    end if;
  end try;
  if ok then
    npass +:= 1;
    printf "ok    %o\n", name;
  else
    nfail +:= 1;
    printf "FAIL  %o  %o\n", name, msg;
  end if;
end procedure;

Check("magma_ns",       File(MAGMA, INT5), 5, false, ~npass, ~nfail);
Check("oscar_ns",       File(OSCAR, INT5), 5, false, ~npass, ~nfail);
Check("both_ns",        File(OSCAR cat ", " cat MAGMA, INT5), 5, false, ~npass, ~nfail);
Check("foreign_and_magma", File(SAGE cat ", " cat MAGMA, INT5), 5, false, ~npass, ~nfail);
Check("mrdi_ns",        File(MRDI, MRDI_INT5), 5, false, ~npass, ~nfail);
Check("mrdi_and_sage",  File(MRDI cat ", " cat SAGE, MRDI_INT5), 5, false, ~npass, ~nfail);
// a file of unknown namespaces only is loaded as an associative array
IsRawInt5 := func< y | Type(y) eq Assoc and IsDefined(y, "data") and y["data"] eq "5" >;
Check("unknown_ns",     File(SAGE, INT5), IsRawInt5, false, ~npass, ~nfail);
Check("polymake_ns",    File(PMK, INT5), IsRawInt5, false, ~npass, ~nfail);
Check("no_ns",          "{" cat INT5 cat "}", IsRawInt5, false, ~npass, ~nfail);
Check("oscar_ns_unknown_type", File(OSCAR, "\"_type\": \"NoSuchType\", \"data\": \"5\""),
      "NoSuchType", true, ~npass, ~nfail);
// instances are given per system; instances of other systems are ignored
Check("instance_other_system", File(MRDI, "\"_type\": {\"name\": \"FiniteField\", \"_instance\": {\"Oscar\": \"fpField\", \"Sage\": \"FiniteField_prime_modn\"}}, \"data\": 7"),
      func< y | Type(y) eq FldFin and #y eq 7 >, false, ~npass, ~nfail);
Check("instance_magma", File(MRDI, "\"_type\": {\"name\": \"InhomogeneousList\", \"_instance\": {\"Magma\": \"Tup\", \"Sage\": \"list\"}, \"params\": [\"String\"]}, \"data\": [\"a\"]"),
      func< y | Type(y) eq Tup >, false, ~npass, ~nfail);
// types of unknown namespaces are loaded as associative arrays
Check("foreign_type", File(MRDI cat ", " cat SAGE, "\"_type\": {\"name\": \"HomogeneousList\", \"params\": {\"name\": \"int\", \"_ns\": \"Sage\"}}, \"data\": [1, 2]"),
      func< y | #y eq 2 and Type(y[1]) eq Assoc and y[2]["data"] eq 2 and y[1]["_type"]["_ns"] eq "Sage" >, false, ~npass, ~nfail);
Check("foreign_type_refs", File(MRDI cat ", " cat SAGE, "\"_type\": {\"name\": \"Matrix\", \"_ns\": \"Sage\", \"params\": \"a1b2c3d4-0000-4000-8000-000000000002\"}, \"data\": [[1]], \"_refs\": {\"a1b2c3d4-0000-4000-8000-000000000002\": {\"_type\": \"Rationals\"}}"),
      func< y | Type(y) eq Assoc and IsDefined(y, "_refs") and IsDefined(y["_refs"], "a1b2c3d4-0000-4000-8000-000000000002") >, false, ~npass, ~nfail);

// nested namespaces: the parent ring ZZ given as typed object with its own _ns
NESTED_OSCAR := "\"_type\": {\"name\": \"ZZRingElem\", \"params\": {\"_ns\": {" cat OSCAR cat "}, \"_type\": \"ZZRing\"}}, \"data\": \"7\"";
Check("nested_oscar_in_magma", File(MAGMA, NESTED_OSCAR), 7, false, ~npass, ~nfail);

// writing: the mrdi namespace by default, files for Oscar 1.8 on request
procedure CheckWrite(name, cond, ~npass, ~nfail)
  if cond then
    npass +:= 1;
    printf "ok    %o\n", name;
  else
    nfail +:= 1;
    printf "FAIL  %o\n", name;
  end if;
end procedure;

R<x, y> := PolynomialRing(Rationals(), 2);
f := x^2 - 3*y;
sm := MaRDIToString(f);
so := MaRDIToString(f : Namespace := "Oscar");
CheckWrite("write_default_mrdi", Index(sm, "\"mrdi\"") gt 0 and Index(sm, "\"Magma\"") gt 0 and Index(sm, "\"PolynomialRing\"") gt 0, ~npass, ~nfail);
CheckWrite("write_oscar", Index(so, "\"Oscar\"") gt 0 and Index(so, "\"Magma\"") eq 0, ~npass, ~nfail);
MaRDIResetState();
g := MaRDIFromString(sm);
CheckWrite("roundtrip_magma", Sprint(g) eq Sprint(f), ~npass, ~nfail);
MaRDIResetState();
g := MaRDIFromString(so);
CheckWrite("roundtrip_oscar", Sprint(g) eq Sprint(f), ~npass, ~nfail);
bad := false;
try
  dummy := MaRDIToString(f : Namespace := "Sage");
catch e
  bad := true;
end try;
CheckWrite("write_unknown_ns_fails", bad, ~npass, ~nfail);

printf "\n%o of %o namespace tests passed.\n", npass, npass + nfail;
quit;
