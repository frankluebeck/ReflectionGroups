############################################################################
##
#W  CharInfo.g            GAP package ReflectionGroups          Frank Lübeck
##
##  Information about the irreducible characters of irreducible finite
##  reflection groups: a record with components
##    charparams:  parameters for the characters
##    charnames:   names (strings, in TeX notation) of the characters
##    extRefl:     positions of the exterior powers of the reflection
##                 representation
##    b, B:        valuation and degree of the fake degrees
##    a, A:        valuation and degree of the generic degrees
##  and possibly further components (like charSymbols).
##  (Translated from the CHEVIE data files for GAP 3 by Meinolf Geck,
##  Frank Lübeck, Jean Michel, Götz Pfeiffer and others. The data for the
##  exceptional groups are in the file CharInfoExceptional.g.)
##

CHEVIE.AddData("CharInfo", "A", function(n)
  local res;
  res := rec(charparams := Partitions(n+1));
  res.charnames := List(res.charparams, IntListToString);
  res.extRefl := List([0..n], i-> Position(res.charparams,
                      Concatenation([n+1-i], 0*[1..i]+1)));
  res.b := List(res.charparams, p-> p*[0..Length(p)-1]);
  res.B := List(res.charparams, p-> Sum(p)*(Sum(p)-1)/2 -
               AssociatedPartition(p)*[0..Length(AssociatedPartition(p))-1]);
  res.a := res.b;
  res.A := res.B;
  return res;
end);

CHEVIE.AddData("CharInfo", "B", function(n)
  local res, lowb;
  res := rec(charparams := PartitionTuples(n, 2));
  res.charnames := List(res.charparams, p-> PartitionTupleToString(p : TeX := false));
  res.extRefl := Concatenation(
       List([0..n-1], i-> Position(res.charparams, [[n-i], 0*[1..i]+1])),
       [Position(res.charparams, [[], 0*[1..n]+1])]);
  res.a := List(res.charparams,
         p-> LowestPowerGenericDegreeSymbol(SymbolPartitionTuple(p, 1)));
  res.A := List(res.charparams,
         p-> HighestPowerGenericDegreeSymbol(SymbolPartitionTuple(p, 1)));
  lowb := function(p)
    local pp, m, res;
    pp := SymbolPartitionTuple(p, 1);
    m := Length(pp[2]);
    res := pp[1]*[m, m-1..0];
    if pp[2] <> [] then
      res := res + pp[2]*[m-1, m-2..0];
    fi;
    return 2*res + Sum(pp[2]) - m*(m-1)*(4*m+1)/6;
  end;
  res.b := List(res.charparams, lowb);
  res.B := res.a + res.A - res.b;
  return res;
end);

CHEVIE.AddData("CharInfo", "D", n-> CHEVIE.GetData("CharInfo", "imp", 2, 2, n));

# names like \phi_{2,1}' for exceptional and dihedral groups
BindGlobal("CHEVIE_ExceptionalCharName", function(x)
  local s;
  s := Concatenation("\\phi_{", String(x[1]), ",", String(x[2]), "}");
  if Length(x) = 3 then
    Append(s, ListWithIdenticalEntries(x[3], '\''));
  fi;
  return s;
end);

CHEVIE.AddData("CharInfo", "I", function(m)
  local res, m1;
  res := rec(charparams := [[1, 0]]);
  if m mod 2 = 0 then
    res.extRefl := [1, 5, 4];
    m1 := QuoInt(m, 2);
    Append(res.charparams, [[1, m1, 1], [1, m1, 2]]);
  else
    res.extRefl := [1, 3, 2];
  fi;
  Add(res.charparams, [1, m]);
  Append(res.charparams, List([1..QuoInt(m-1, 2)], i-> [2, i]));
  res.charnames := List(res.charparams, CHEVIE_ExceptionalCharName);
  res.b := List(res.charparams, x-> x[2]);
  res.B := List(res.charparams, function(phi)
    if phi[1] = 1 then
      return phi[2];
    else
      return m - phi[2];
    fi;
  end);
  # the generic degrees have valuation 1 and degree m-1, except for the
  # trivial and sign character
  res.a := List(res.charparams, function(phi)
    if phi = [1, 0] then
      return 0;
    elif phi = [1, m] then
      return m;
    else
      return 1;
    fi;
  end);
  res.A := List(res.charparams, function(phi)
    if phi = [1, 0] then
      return 0;
    elif phi = [1, m] then
      return m;
    else
      return m-1;
    fi;
  end);
  return res;
end);

CHEVIE.AddData("CharInfo", "imp", function(de, e, r)
  local res, d, t, tt, s, v;
  res := rec();
  d := QuoInt(de, e);
  if e = 1 then
    res.charparams := PartitionTuples(r, de);
    s := 0*[1..d];
    s[1] := 1;
    res.charSymbols := List(res.charparams, x-> SymbolPartitionTuple(x, s));
  else
    res.charparams := [];
    for t in PartitionTuples(r, de) do
      tt := List([1..e]*d, i-> Rotation(t, i));
      if t = Minimum(tt) then
        s := Position(tt, t);
        if s = e then
          Add(res.charparams, t);
        else
          t := t{[1..s*d]};
          s := QuoInt(e, s);
          Append(res.charparams, List([0..s-1],
                                      i-> Concatenation(t, [s, i])));
        fi;
      fi;
    od;
    if d = 1 then
      res.charSymbols := List(res.charparams,
                              x-> SymbolPartitionTuple(x, 0));
    fi;
  fi;
  t := List([r, r-1..0], function(i)
    local v;
    v := List([1..Maximum(de, 2)], x-> []);
    if i > 0 then
      v[1] := [i];
    fi;
    v[2] := 0*[1..r-i] + 1;
    return v;
  end);
  if e > 1 then
    t := List(t, v-> Minimum(List([1..e], i-> Rotation(v, i*d))));
  fi;
  res.extRefl := List(t, v-> Position(res.charparams, v));
  if e = 1 or d = 1 then
    res.A := List(res.charSymbols, HighestPowerGenericDegreeSymbol);
    res.a := List(res.charSymbols, LowestPowerGenericDegreeSymbol);
    res.B := List(res.charSymbols, HighestPowerFakeDegreeSymbol);
    res.b := List(res.charSymbols, LowestPowerFakeDegreeSymbol);
  fi;
  res.charnames := List(res.charparams, function(s)
    if IsList(s[Length(s)]) and Sum(s, Sum) = 1 then
      return CHEVIE_FormatRootOfUnity(E(Length(s))^(Position(s, [1])-1), true);
    else
      return PartitionTupleToString(s : TeX);
    fi;
  end);
  return res;
end);

############################################################################
##  twisted types (Coxeter cosets): the characters are the phi-stable 
##  irreducible characters (with preferred extensions)

CHEVIE.AddData("CharInfo", "2A", n-> CHEVIE.GetData("CharInfo", "A", n));

# the preferred characters for 2D
CHEVIE.AddData("IsPreferred", "2D", function(pp)
  pp := SymbolPartitionTuple(pp, 0);
  return pp[1] > pp[2];
end);

CHEVIE.AddData("CharInfo", "2D", function(n)
  local res;
  res := rec(charparams := Filtered(PartitionTuples(n, 2), 
                                    CHEVIE.RawData("IsPreferred", "2D")));
  res.extRefl := List([0..n-2], i-> [0*[1..i]+1, [n-i]]);
  Append(res.extRefl, [[[1], 0*[1..n-1]+1], [[], 0*[1..n]+1]]);
  res.extRefl := List(res.extRefl, x-> PositionProperty(res.charparams, 
                      y-> y = x or y = Reversed(x)));
  res.charnames := List(res.charparams, p-> PartitionTupleToString(p : TeX := false));
  return res;
end);

CHEVIE.AddData("CharInfo", "2I", function(m)
  local res;
  res := rec(extRefl := [1, 3, 2]);
  if m = 4 then 
    res.charparams := [[[2], []], [[], [1, 1]], [[1], [1]]];
    res.b := [0, 4, 1];
    res.B := [0, 4, 3];
    res.charnames := List(res.charparams, p-> PartitionTupleToString(p : TeX := false));
  else 
    res.charparams := Concatenation([[1, 0], [1, m]],
                        List([1..QuoInt(m-1, 2)], i-> [2, i]));
    res.b := List(res.charparams, x-> x[2]);
    res.B := Concatenation([0, m], List([1..QuoInt(m-1, 2)], i-> m-i));
    res.charnames := List(res.charparams, CHEVIE_ExceptionalCharName);
  fi;
  return res;
end);
