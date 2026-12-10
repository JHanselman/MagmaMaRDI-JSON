// Structural comparison used by the round-trip tests: generator names,
// field types (FldQuad vs FldNum) and printing may differ after loading.

function ff_coords(e)
  return [Integers() ! c : c in Eltseq(e, PrimeField(Parent(e)))];
end function;

function same(p, q)
  if Type(p) eq Assoc and Type(q) eq Assoc then
    if Keys(p) ne Keys(q) then
      return false;
    end if;
    return forall{k : k in Keys(p) | same(p[k], q[k])};
  end if;
  if Type(p) in {List, Tup, SeqEnum} and Type(q) in {List, Tup, SeqEnum} then
    return #p eq #q and forall{j : j in [1..#p] | same(p[j], q[j])};
  end if;
  if Type(p) eq FldFinElt and Type(q) eq FldFinElt then
    return ff_coords(p) eq ff_coords(q);
  end if;
  if Type(p) eq SetIndx and Type(q) eq SetIndx then
    return same([x : x in p], [x : x in q]);
  end if;
  if Type(p) in {ModMatRngElt, ModMatFldElt, AlgMatElt} and Type(q) in {ModMatRngElt, ModMatFldElt, AlgMatElt} then
    return Nrows(p) eq Nrows(q) and Ncols(p) eq Ncols(q) and same(Eltseq(p), Eltseq(q));
  end if;
  if Type(p) eq RngUPolElt and Type(q) eq RngUPolElt then
    return same(Coefficients(p), Coefficients(q));
  end if;
  // number fields and their elements: compare defining data / minimal
  // polynomials (generator names and FldQuad vs FldNum may differ)
  NFC := {FldNum, FldQuad, FldCyc};
  NFE := {FldNumElt, FldQuadElt, FldCycElt};
  if Type(p) in NFC and Type(q) in NFC then
    return Degree(p) eq Degree(q) and AbsoluteDegree(p) eq AbsoluteDegree(q)
      and IsSimple(p) eq IsSimple(q) and same(DefiningPolynomial(p), DefiningPolynomial(q));
  end if;
  if Type(p) in NFE and Type(q) in NFE then
    return Eltseq(AbsoluteMinimalPolynomial(p)) eq Eltseq(AbsoluteMinimalPolynomial(q));
  end if;
  // polynomial rings: rank, names and monomial order (part of a Magma ring)
  if Type(p) eq RngMPol and Type(q) eq RngMPol and p cmpeq Generic(p) and q cmpeq Generic(q) then
    return Rank(p) eq Rank(q) and MonomialOrder(p) eq MonomialOrder(q)
      and [Sprint(p.i) : i in [1..Rank(p)]] eq [Sprint(q.i) : i in [1..Rank(q)]];
  end if;
  // ideals: compare reduced Groebner bases
  if Type(p) eq RngMPol and Type(q) eq RngMPol and not (p cmpeq Generic(p)) then
    return same(GroebnerBasis(p), GroebnerBasis(q));
  end if;
  // polynomials: compare exponents and coefficients (variable names of
  // finite fields are not stored by Oscar, so printing can differ)
  if Type(p) eq RngMPolElt and Type(q) eq RngMPolElt then
    cp, mp := CoefficientsAndMonomials(p);
    cq, mq := CoefficientsAndMonomials(q);
    return [Exponents(m) : m in mp] eq [Exponents(m) : m in mq] and same(cp, cq)
      and MonomialOrder(Parent(p)) eq MonomialOrder(Parent(q));
  end if;
  FRE := ["FldFunRatElt", "FldFunRatUElt", "FldFunRatMElt"];
  if Sprint(Type(p)) in FRE and Sprint(Type(q)) in FRE then
    return same(Numerator(p), Numerator(q)) and same(Denominator(p), Denominator(q));
  end if;
  if ISA(Type(p), Map) and ISA(Type(q), Map) then
    gp := [Domain(p).i : i in [1..Rank(Domain(p))]];
    gq := [Domain(q).i : i in [1..Rank(Domain(q))]];
    return same([p(g) : g in gp], [q(g) : g in gq]);
  end if;
  if Type(p) eq FldFunRat and Type(q) eq FldFunRat then
    return Rank(p) eq Rank(q) and BaseRing(p) cmpeq BaseRing(q);
  end if;
  if Type(p) eq GrpPerm and Type(q) eq GrpPerm then
    return #p eq #q and Degree(p) eq Degree(q);
  end if;
  if Type(p) eq GrpMat and Type(q) eq GrpMat then
    return Degree(p) eq Degree(q) and Ngens(p) eq Ngens(q)
      and forall{i : i in [1..Ngens(p)] | same(Matrix(p.i), Matrix(q.i))};
  end if;
  if Type(p) eq GrpPermElt and Type(q) eq GrpPermElt then
    return Eltseq(p) eq Eltseq(q);
  end if;
  if Type(p) eq GrpMatElt and Type(q) eq GrpMatElt then
    return same(Matrix(p), Matrix(q));
  end if;
  if Type(p) eq GrpAb and Type(q) eq GrpAb then
    return Invariants(p) eq Invariants(q);
  end if;
  try
    if p eq q then
      return true;
    end if;
  catch e
    dummy := 0;
  end try;
  return Sprint(p) eq Sprint(q);
end function;

