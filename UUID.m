// ---------------------------------------------------------------------------
// UUID.m -- version 4 UUIDs (RFC 4122), written in lower case.
// ---------------------------------------------------------------------------

UUID_HEX := "0123456789abcdef";

intrinsic MaRDIUUID4() -> MonStgElt
{A random version 4 UUID.}
  digits := [Random(0, 15) : i in [1..32]];
  digits[13] := 4;                    // version
  digits[17] := 8 + Random(0, 3);     // variant 10xx
  hex := &cat [UUID_HEX[d + 1] : d in digits];
  return Substring(hex, 1, 8) cat "-" cat Substring(hex, 9, 4) cat "-"
       cat Substring(hex, 13, 4) cat "-" cat Substring(hex, 17, 4) cat "-"
       cat Substring(hex, 21, 12);
end intrinsic;

intrinsic MaRDIIsUUID(s::MonStgElt) -> BoolElt
{Whether s has the shape of a UUID (8-4-4-4-12 hexadecimal digits). Upper and lower case are accepted.}
  if #s ne 36 then
    return false;
  end if;
  for i in [1..36] do
    c := s[i];
    if i in {9, 14, 19, 24} then
      if c ne "-" then
        return false;
      end if;
    elif not (c in "0123456789abcdefABCDEF") then
      return false;
    end if;
  end for;
  return true;
end intrinsic;
