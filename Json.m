// ---------------------------------------------------------------------------
// Json.m -- a small, linear-time JSON reader/writer for Magma.
//
// Representation of JSON values in Magma:
//   object  -> Assoc with MonStgElt keys
//   array   -> List  (the writer also accepts SeqEnum)
//   string  -> MonStgElt
//   number  -> RngIntElt if it is written without '.', 'e', 'E',
//              otherwise the exact FldRatElt value of the decimal number
//   true/false -> BoolElt
//   null    -> JsonNull
// ---------------------------------------------------------------------------

declare type JsonNull;

intrinsic Print(X::JsonNull)
{Print the JSON null value.}
  printf "null";
end intrinsic;

intrinsic 'eq'(X::JsonNull, Y::JsonNull) -> BoolElt
{All JSON nulls are equal.}
  return true;
end intrinsic;

intrinsic MaRDINull() -> JsonNull
{The JSON null value. It corresponds to Julia's `nothing` in Oscar files.}
  return New(JsonNull);
end intrinsic;

JSON_WS := " \t\n\r";
JSON_NUMCHARS := "+-0123456789.eE";
JSON_HEX := "0123456789abcdef";

// ---------------------------------------------------------------------------
// Numbers
// ---------------------------------------------------------------------------

// Parse an unsigned string of decimal digits ("" -> 0).
function DigitsToInteger(s)
  if #s eq 0 then
    return 0;
  end if;
  return StringToInteger(s);
end function;

// Exact value of a decimal number string such as "-1.25e-3" as a rational.
// Returns the value and whether the string looked like an integer.
function DecimalToRational(t)
  s := t;
  sign := 1;
  if #s gt 0 and s[1] eq "-" then
    sign := -1;
    s := Substring(s, 2, #s - 1);
  elif #s gt 0 and s[1] eq "+" then
    s := Substring(s, 2, #s - 1);
  end if;
  if #s eq 0 then
    error "MaRDI: invalid number '" cat t cat "'";
  end if;
  // exponent
  k := Index(s, "e");
  if k eq 0 then
    k := Index(s, "E");
  end if;
  ex := 0;
  is_int := true;
  if k gt 0 then
    is_int := false;
    es := Substring(s, k + 1, #s - k);
    esign := 1;
    if #es gt 0 and es[1] eq "-" then
      esign := -1;
      es := Substring(es, 2, #es - 1);
    elif #es gt 0 and es[1] eq "+" then
      es := Substring(es, 2, #es - 1);
    end if;
    ex := esign * DigitsToInteger(es);
    s := Substring(s, 1, k - 1);
  end if;
  // decimal point
  k := Index(s, ".");
  if k gt 0 then
    is_int := false;
    ip := Substring(s, 1, k - 1);
    fp := Substring(s, k + 1, #s - k);
  else
    ip := s;
    fp := "";
  end if;
  val := Rationals() ! (DigitsToInteger(ip) * 10^#fp + DigitsToInteger(fp));
  val := sign * val / 10^#fp;
  if ex ge 0 then
    val := val * 10^ex;
  else
    val := val / 10^(-ex);
  end if;
  return val, is_int;
end function;

// ---------------------------------------------------------------------------
// Parser (recursive descent over a position index; linear time)
// ---------------------------------------------------------------------------

forward JsonParseValue;

// first position >= pos that is not white space
function JsonSkipWhitespace(s, pos, n)
  while pos le n and s[pos] in JSON_WS do
    pos +:= 1;
  end while;
  return pos;
end function;

// UTF-8 encoding of a unicode code point (for \uXXXX escapes)
function JsonUtf8(cp)
  if cp lt 128 then
    return CodeToString(cp);
  elif cp lt 2048 then
    return CodeToString(192 + (cp div 64)) cat CodeToString(128 + (cp mod 64));
  elif cp lt 65536 then
    return CodeToString(224 + (cp div 4096)) cat CodeToString(128 + ((cp div 64) mod 64))
           cat CodeToString(128 + (cp mod 64));
  else
    return CodeToString(240 + (cp div 262144)) cat CodeToString(128 + ((cp div 4096) mod 64))
           cat CodeToString(128 + ((cp div 64) mod 64)) cat CodeToString(128 + (cp mod 64));
  end if;
end function;

// resolve the escape sequences of a JSON string body
function JsonUnescape(t)
  pieces := [];
  i := 1;
  m := #t;
  while i le m do
    c := t[i];
    if c ne "\\" then
      Append(~pieces, c);
      i +:= 1;
    else
      if i eq m then
        error "MaRDI: invalid escape sequence in JSON string";
      end if;
      c2 := t[i + 1];
      if c2 eq "u" then
        cp := StringToInteger(Substring(t, i + 2, 4), 16);
        i +:= 6;
        // surrogate pairs
        if cp ge 55296 and cp le 56319 and i + 5 le m and t[i] eq "\\" and t[i + 1] eq "u" then
          lo := StringToInteger(Substring(t, i + 2, 4), 16);
          if lo ge 56320 and lo le 57343 then
            cp := 65536 + (cp - 55296) * 1024 + (lo - 56320);
            i +:= 6;
          end if;
        end if;
        Append(~pieces, JsonUtf8(cp));
      else
        if c2 eq "n" then
          Append(~pieces, "\n");
        elif c2 eq "t" then
          Append(~pieces, "\t");
        elif c2 eq "r" then
          Append(~pieces, "\r");
        elif c2 eq "b" then
          Append(~pieces, CodeToString(8));
        elif c2 eq "f" then
          Append(~pieces, CodeToString(12));
        else
          // \" \\ \/
          Append(~pieces, c2);
        end if;
        i +:= 2;
      end if;
    end if;
  end while;
  if #pieces eq 0 then
    return "";
  end if;
  return &cat pieces;
end function;

// s[pos] is the opening quote.
function JsonParseString(s, pos, n)
  start := pos + 1;
  i := start;
  has_escape := false;
  while i le n do
    c := s[i];
    if c eq "\"" then
      t := (i gt start) select Substring(s, start, i - start) else "";
      if has_escape then
        t := JsonUnescape(t);
      end if;
      return t, i + 1;
    elif c eq "\\" then
      has_escape := true;
      i +:= 2;
    else
      i +:= 1;
    end if;
  end while;
  error "MaRDI: unterminated string in JSON input";
end function;

// s[pos] starts a number; returns the value and the position after it
function JsonParseNumber(s, pos, n)
  start := pos;
  while pos le n and s[pos] in JSON_NUMCHARS do
    pos +:= 1;
  end while;
  t := Substring(s, start, pos - start);
  val, is_int := DecimalToRational(t);
  if is_int then
    return Integers() ! val, pos;
  end if;
  return val, pos;
end function;

// s[pos] is "{"; returns an Assoc and the position after the closing brace
function JsonParseObject(s, pos, n)
  obj := AssociativeArray();
  pos := JsonSkipWhitespace(s, pos + 1, n);
  if pos le n and s[pos] eq "}" then
    return obj, pos + 1;
  end if;
  while true do
    pos := JsonSkipWhitespace(s, pos, n);
    if pos gt n or s[pos] ne "\"" then
      error "MaRDI: expected a string key in JSON object at position " cat IntegerToString(pos);
    end if;
    k, pos := JsonParseString(s, pos, n);
    pos := JsonSkipWhitespace(s, pos, n);
    if pos gt n or s[pos] ne ":" then
      error "MaRDI: expected ':' in JSON object at position " cat IntegerToString(pos);
    end if;
    v, pos := JsonParseValue(s, pos + 1, n);
    obj[k] := v;
    pos := JsonSkipWhitespace(s, pos, n);
    if pos gt n then
      error "MaRDI: unterminated JSON object";
    end if;
    if s[pos] eq "," then
      pos +:= 1;
    elif s[pos] eq "}" then
      return obj, pos + 1;
    else
      error "MaRDI: expected ',' or '}' in JSON object at position " cat IntegerToString(pos);
    end if;
  end while;
end function;

// s[pos] is "["; returns a List and the position after the closing bracket
function JsonParseArray(s, pos, n)
  arr := [* *];
  pos := JsonSkipWhitespace(s, pos + 1, n);
  if pos le n and s[pos] eq "]" then
    return arr, pos + 1;
  end if;
  while true do
    v, pos := JsonParseValue(s, pos, n);
    Append(~arr, v);
    pos := JsonSkipWhitespace(s, pos, n);
    if pos gt n then
      error "MaRDI: unterminated JSON array";
    end if;
    if s[pos] eq "," then
      pos +:= 1;
    elif s[pos] eq "]" then
      return arr, pos + 1;
    else
      error "MaRDI: expected ',' or ']' in JSON array at position " cat IntegerToString(pos);
    end if;
  end while;
end function;

// parse any JSON value starting at (or after white space at) pos;
// returns the value and the position after it
function JsonParseValue(s, pos, n)
  pos := JsonSkipWhitespace(s, pos, n);
  if pos gt n then
    error "MaRDI: unexpected end of JSON input";
  end if;
  c := s[pos];
  if c eq "{" then
    return JsonParseObject(s, pos, n);
  elif c eq "[" then
    return JsonParseArray(s, pos, n);
  elif c eq "\"" then
    return JsonParseString(s, pos, n);
  elif c eq "t" then
    if pos + 3 le n and Substring(s, pos, 4) eq "true" then
      return true, pos + 4;
    end if;
  elif c eq "f" then
    if pos + 4 le n and Substring(s, pos, 5) eq "false" then
      return false, pos + 5;
    end if;
  elif c eq "n" then
    if pos + 3 le n and Substring(s, pos, 4) eq "null" then
      return New(JsonNull), pos + 4;
    end if;
  elif c in "-0123456789" then
    return JsonParseNumber(s, pos, n);
  end if;
  error "MaRDI: unexpected character '" cat c cat "' in JSON input at position " cat IntegerToString(pos);
end function;

// parse a complete JSON document (nothing but white space may follow)
function JsonParseDocument(s)
  n := #s;
  v, pos := JsonParseValue(s, 1, n);
  pos := JsonSkipWhitespace(s, pos, n);
  if pos le n then
    error "MaRDI: trailing characters after JSON document at position " cat IntegerToString(pos);
  end if;
  return v;
end function;

intrinsic MaRDIJsonParse(s::MonStgElt) -> .
{Parse a JSON document. Objects become associative arrays, arrays become lists.}
  return JsonParseDocument(s);
end intrinsic;

// ---------------------------------------------------------------------------
// Writer
// ---------------------------------------------------------------------------

// escape quotes, backslashes and the usual control characters
function JsonEscape(t)
  if not ("\"" in t or "\\" in t or "\n" in t or "\r" in t or "\t" in t) then
    return t;
  end if;
  pieces := [];
  for i in [1..#t] do
    c := t[i];
    if c eq "\"" then
      Append(~pieces, "\\\"");
    elif c eq "\\" then
      Append(~pieces, "\\\\");
    elif c eq "\n" then
      Append(~pieces, "\\n");
    elif c eq "\r" then
      Append(~pieces, "\\r");
    elif c eq "\t" then
      Append(~pieces, "\\t");
    else
      Append(~pieces, c);
    end if;
  end for;
  return &cat pieces;
end function;

// Keys of the MaRDI format first (in the order Oscar writes them), the rest sorted.
JSON_KEY_ORDER := ["_ns", "_type", "name", "_instance", "params", "data", "id", "_refs"];

// keys of a JSON object in the order they are written
function JsonSortedKeys(obj)
  ks := Keys(obj);
  first := [k : k in JSON_KEY_ORDER | k in ks];
  rest := Sort([k : k in ks | not (k in JSON_KEY_ORDER)]);
  return first cat rest;
end function;

// append the JSON text of x to the sequence of strings pieces
// (joined once at the end, which keeps writing linear in the size)
procedure JsonWrite(x, ~pieces)
  T := Type(x);
  if T eq MonStgElt then
    Append(~pieces, "\"" cat JsonEscape(x) cat "\"");
  elif T eq BoolElt then
    Append(~pieces, x select "true" else "false");
  elif T eq RngIntElt then
    Append(~pieces, IntegerToString(x));
  elif T eq JsonNull then
    Append(~pieces, "null");
  elif T eq Assoc then
    Append(~pieces, "{");
    is_first := true;
    for k in JsonSortedKeys(x) do
      if not is_first then
        Append(~pieces, ",");
      end if;
      is_first := false;
      Append(~pieces, "\"" cat JsonEscape(k) cat "\":");
      JsonWrite(x[k], ~pieces);
    end for;
    Append(~pieces, "}");
  elif T eq List or T eq SeqEnum then
    Append(~pieces, "[");
    for i in [1..#x] do
      if i gt 1 then
        Append(~pieces, ",");
      end if;
      JsonWrite(x[i], ~pieces);
    end for;
    Append(~pieces, "]");
  else
    error "MaRDI: cannot write a value of type " cat Sprint(T) cat " as JSON";
  end if;
end procedure;

// the JSON text of x
function JsonToString(x)
  pieces := [];
  JsonWrite(x, ~pieces);
  return &cat pieces;
end function;

intrinsic MaRDIJsonString(x::Any) -> MonStgElt
{Convert a JSON value (associative array / list / string / integer / boolean / JsonNull) to a JSON string.}
  return JsonToString(x);
end intrinsic;
