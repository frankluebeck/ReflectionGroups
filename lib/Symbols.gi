############################################################################
##  
#W  Symbols.gi            GAP package ReflectionGroups          Frank Lübeck
##  
##  The files Symbols.g{d,i} contain functions for partitions, beta sets
##  and symbols (as in the CHEVIE package by Jean Michel for GAP 3).
##  

###########################################################################
##  
##  <#GAPDoc Label="PartitionTupleToString">
##  <ManSection >
##  <Func Arg="l, i" Name="Rotation" />
##  <Func Arg="l" Name="Rotations" />
##  <Func Arg="t" Name="PartitionTupleToString" />
##  <Func Arg="beta, n" Name="ShiftBeta" />
##  <Func Arg="beta" Name="PartBeta" />
##  <Returns>a list, a string, a list of beta numbers, a partition</Returns>
##  <Description>
##  <Ref Func="Rotation"/> returns the list <A>l</A> cyclically rotated by 
##  <A>i</A> positions to the left, <Ref Func="Rotations"/> returns all 
##  rotations of <A>l</A>.
##  <P/>
##  <Ref Func="PartitionTupleToString"/> returns a string for a tuple 
##  <A>t</A> of partitions (the partitions as by <Ref 
##  Func="IntListToString"/> joined with dots). Such a tuple may end with 
##  two integers <C>d, i</C>, this denotes the
##  <C>i</C>-th of <C>d</C> characters corresponding to a tuple which is 
##  invariant under a rotation of order <C>d</C>; this is indicated by 
##  <C>+</C>, <C>-</C> or a root of unity. With the option <C>TeX</C> a
##  &TeX; version is returned.
##  <P/>
##  <Ref Func="ShiftBeta"/> shifts a list <A>beta</A> of beta numbers by 
##  <A>n</A> and <Ref Func="PartBeta"/> returns the partition with beta
##  numbers <A>beta</A> (see <Ref BookName="Reference" Func="BetaSet"/>).
##  <Example>
##  gap> Rotation([1,2,3,4], 1);
##  [ 2, 3, 4, 1 ]
##  gap> PartitionTupleToString([[2,1],[],[1,1]]);
##  "21..11"
##  gap> PartitionTupleToString([[1,1],2,1]);
##  "11-"
##  gap> PartitionTupleToString([[1,1],[1],3,1] : TeX);
##  "11.1\\cdot \\zeta_3"
##  gap> ShiftBeta([1,3], 2);
##  [ 0, 1, 3, 5 ]
##  gap> PartBeta([0, 1, 3, 5]);
##  [ 2, 1 ]
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
InstallGlobalFunction(Rotation, function(s, i)
  local e;
  e := Length(s);
  if e = 0 then
    return [];
  fi;
  i := i mod e;
  return Concatenation(s{[i+1..e]}, s{[1..i]});
end);

InstallGlobalFunction(Rotations, s-> List([0..Length(s)-1], 
                                          i-> Rotation(s, i)));

##  string for a root of unity, as in CHEVIE's Format
InstallGlobalFunction(CHEVIE_FormatRootOfUnity, function(z, TeX)
  local n, k;
  if z = 1 then
    return "1";
  elif z = -1 then
    return "-1";
  fi;
  n := Order(z);
  k := First([1..n], j-> E(n)^j = z);
  if TeX then
    if k = 1 then
      return Concatenation("\\zeta_", TeXBracket(n));
    else
      return Concatenation("\\zeta_", TeXBracket(n), "^", TeXBracket(k));
    fi;
  else
    if k = 1 then
      return Concatenation("E", String(n));
    else
      return Concatenation("E", String(n), "^", String(k));
    fi;
  fi;
end);

InstallGlobalFunction(PartitionTupleToString, function(s)
  local TeX, v, res;
  TeX := ValueOption("TeX") = true;
  if IsInt(s[Length(s)]) then 
    v := E(s[Length(s)-1])^s[Length(s)];
    if v = 1 then 
      v := "+";
    elif v = -1 then 
      v := "-";
    else 
      v := CHEVIE_FormatRootOfUnity(v, TeX);
    fi;
    res := JoinStringsWithSeparator(List(s{[1..Length(s)-2]}, 
                                         IntListToString), ".");
    if TeX then 
      Append(res, "\\cdot ");
    fi;
    return Concatenation(res, v);
  else 
    return JoinStringsWithSeparator(List(s, IntListToString), ".");
  fi;
end);

InstallGlobalFunction(ShiftBeta, function(beta, n)
  if n >= 0 then 
    return Concatenation([0..n-1], beta + n);
  elif beta{[1..-n]} <> [0..-n-1] then 
    Error("ShiftBeta: cannot shift ", beta, " by ", n);
  else 
    return beta{[1-n..Length(beta)]} + n;
  fi;
end);

InstallGlobalFunction(PartBeta, function(b)
  if Length(b) = 0 then 
    return [];
  fi;
  return Reversed(Filtered(b - [0..Length(b)-1], x-> x <> 0));
end);

###########################################################################
##  
##  <#GAPDoc Label="SymbolPartitionTuple">
##  <ManSection >
##  <Func Arg="p, s" Name="SymbolPartitionTuple" />
##  <Func Arg="S" Name="FullSymbol" />
##  <Func Arg="S" Name="DefectSymbol" />
##  <Func Arg="S" Name="RankSymbol" />
##  <Func Arg="S" Name="LowestPowerFakeDegreeSymbol" />
##  <Func Arg="S" Name="HighestPowerFakeDegreeSymbol" />
##  <Func Arg="S" Name="LowestPowerGenericDegreeSymbol" />
##  <Func Arg="S" Name="HighestPowerGenericDegreeSymbol" />
##  <Returns>a symbol or an integer</Returns>
##  <Description>
##  A <E>symbol</E> is a tuple of lists of beta numbers. Symbols are used
##  to parametrize the irreducible characters of the groups 
##  <M>G(e,1,r)</M> and <M>G(e,e,r)</M> and the unipotent characters of 
##  the corresponding (generic) groups, see <Cite Key="Car85" Where="Chapter
##  13"/> for the classical groups and <Cite Key="Mal95"/> for the general 
##  case. <P/>
##  
##  <Ref Func="SymbolPartitionTuple"/> returns the symbol of shape <A>s</A>
##  for a tuple of partitions <A>p</A> (when <A>s</A> is a positive integer 
##  it is interpreted as <C>[s,0,0,...]</C>, when it is negative as 
##  <C>[0,-s,-s,...]</C>; the principal series of <M>G(e,1,r)</M> 
##  corresponds to <C>s = 1</C>, that of <M>G(e,e,r)</M> to <C>s = 0</C>).
##  <P/>
##  <Ref Func="FullSymbol"/> expands a symbol given in the short form for 
##  symbols invariant under a rotation, <Ref Func="DefectSymbol"/> and 
##  <Ref Func="RankSymbol"/> return the defect and rank of a symbol. The 
##  other functions return the valuations and degrees of the fake degree 
##  and the generic degree of the character or unipotent character 
##  corresponding to a symbol <A>S</A>.
##  <Example>
##  gap> S := SymbolPartitionTuple([[2,1],[1]], 1);
##  [ [ 1, 3 ], [ 1 ] ]
##  gap> RankSymbol(S); DefectSymbol(S);
##  4
##  1
##  gap> LowestPowerFakeDegreeSymbol(S); HighestPowerFakeDegreeSymbol(S);
##  3
##  11
##  gap> LowestPowerGenericDegreeSymbol(S); 
##  3
##  gap> HighestPowerGenericDegreeSymbol(S);
##  11
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
InstallGlobalFunction(SymbolPartitionTuple, function(p, s)
  local e, l;
  if IsInt(p[Length(p)]) then 
    l := Length(p) - 2;
    e := l*p[Length(p)-1];
  else 
    e := Length(p);
    l := Length(p);
  fi;
  if IsInt(s) then 
    if s < 0 then 
      s := Concatenation([0], 0*[1..l-1] - s);
    else 
      s := Concatenation([s], 0*[1..l-1]);
    fi;
  else 
    s := s{[1..l]};
  fi;
  s := List(p{[1..l]}, Length) - s;
  s := Maximum(s) - s;
  p := StructuralCopy(p);
  p{[1..l]} := List([1..l], i-> ShiftBeta(BetaSet(p[i]), s[i]));
  return p;
end);

InstallGlobalFunction(FullSymbol, function(S)
  local m;
  if Length(S) = 0 or IsList(S[Length(S)]) then 
    return S;
  fi;
  m := S[Length(S)-1]; 
  return Concatenation(List([1..m], 
                       i-> List(S{[1..Length(S)-2]}, ShallowCopy)));
end);

InstallGlobalFunction(DefectSymbol, function(s)
  if Length(s) = 1 or not IsList(s[Length(s)]) then 
    return 0;
  fi;
  return Length(s[1]) - Length(s[2]);
end);

InstallGlobalFunction(RankSymbol, function(s)
  local ss, e;
  s := FullSymbol(s);
  ss := Sum(s, Length);
  e := Length(s);
  if e = 0 then 
    return 0;
  fi;
  return Sum(s, Sum) - QuoInt((ss-1)*(ss-e+1), 2*e);
end);

InstallGlobalFunction(LowestPowerFakeDegreeSymbol, function(s)
  local res, gamma, d, e;
  s := FullSymbol(s);
  d := DefectSymbol(s);
  if not d in [0,1] then 
    return -1;
  fi;
  e := Length(s);
  res := e*Sum(Filtered(s, x-> x <> []), 
               S-> S*[Length(S)-1, Length(S)-2..0]);
  gamma := i-> List(i+[0..e-1], x-> x mod e) * List(s, Sum);
  if d = 1 then 
    res := res + gamma(0);
  else 
    res := res + Minimum(List([0..e-1], gamma));
  fi;
  return res - Sum(e*[1..QuoInt(Sum(s, Length), e)-1] + (d mod 2), 
                   x-> x*(x-1)/2);
end);

InstallGlobalFunction(HighestPowerFakeDegreeSymbol, function(s)
  local res, gamma, r, d, e;
  s := FullSymbol(s);
  e := Length(s);
  d := DefectSymbol(s);
  if not d in [0,1] then 
    return -1;
  fi;
  r := RankSymbol(s); 
  if d = 1 then 
    res := e*r*(r+1)/2;
  else 
    res := e*r*(r-1)/2 + r;
  fi;
  res := res + e*Sum(Filtered(s, x-> x <> []), 
                     S-> S*[0..Length(S)-1] - Sum(S, l-> l*(l+1)/2));
  gamma := i-> List(i+[0..e-1], x-> x mod e) * List(s, Sum);
  if d = 1 then 
    res := res + gamma(0);
  else 
    res := res + Maximum(List([0..e-1], gamma));
  fi;
  return res - Sum(e*[1..QuoInt(Sum(s, Length), e)-1] + (d mod 2), 
                   x-> x*(x-1)/2);
end);

InstallGlobalFunction(LowestPowerGenericDegreeSymbol, function(p)
  local m, e;
  p := FullSymbol(p);
  e := Length(p);
  p := Concatenation(p); 
  Sort(p); 
  m := Length(p);
  return p*[m-1, m-2..0] - QuoInt(m*(m-e)*(2*m-3-e), 12*e);
end);

InstallGlobalFunction(HighestPowerGenericDegreeSymbol, function(p)
  local m, r, e;
  p := FullSymbol(p);
  r := RankSymbol(p);
  e := Length(p);
  p := Concatenation(p); 
  Sort(p); 
  m := Length(p);
  if (m mod e) = 1 then 
    r := e*r*(r+1)/2;
  else 
    r := e*r*(r-1)/2 + r;
  fi;
  return r + p*[0..m-1] - Sum(p, x-> e*x*(x+1)/2) 
           - QuoInt(m*(m-e)*(2*m-3-e), 12*e);
end);

###########################################################################
##  
##  <#GAPDoc Label="TeXStrip">
##  <ManSection >
##  <Func Arg="s" Name="TeXStrip" />
##  <Returns>a string</Returns>
##  <Description>
##  This function returns a simplified version of a string <A>s</A> in &TeX;
##  notation as used for names of characters and classes.
##  <Example>
##  gap> TeXStrip("\\phi_{1,3}'");
##  "phi{1,3}'"
##  gap> TeXStrip("A_1+\\tilde A_1");
##  "A1+~A1"
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
InstallGlobalFunction(TeXStrip, function(s)
  local reps, f, a, res, i;
  reps := [ ["_",""], ["$",""], ["\\tilde ","~"], ["{",""], ["}",""],
            ["\\phi","ph"], ["\\otimes",","], ["\\cdot",""], ["\\zeta","E"],
            ["\\varepsilon","eps"], ["\\gamma","gamma"], 
            ["\\lambda","lambda"], ["\\mu","mu"], ["\\theta","theta"],
            ["\\nu","nu"], ["\\rho","r"], ["\\sigma","sigma"], 
            ["\\chi","chi"], ["\\BZ","Z"], ["\\!\\wedge\\!","."], 
            ["\\wedge",""], ["\\overline","'"], ["^\\hbox",""], [" ",""] ];
  s := ShallowCopy(s);
  for a in reps do
    s := ReplacedString(s, a[1], a[2]);
  od;
  # single 'i' becomes 'I'
  res := ShallowCopy(s);
  for i in [1..Length(s)] do
    if s[i] = 'i' and (i = Length(s) or not s[i+1] in CHARS_LALPHA) and 
       (i = 1 or not s[i-1] in CHARS_LALPHA) then
      res[i] := 'I';
    fi;
  od;
  s := res;
  if Length(s) > 0 and s[1] = '^' then 
    s := s{[2..Length(s)]};
  fi;
  # "ph1,3" becomes "phi{1,3}"
  f := function(s)
    local p, i;
    p := PositionSublist(s, "ph");
    if p = fail then 
      return s;
    fi;
    i := p+2; 
    while i <= Length(s) and s[i] in "0123456789," do 
      i := i+1;
    od;
    return Concatenation(s{[1..p-1]}, "phi{", s{[p+2..i-1]}, "}", 
                         f(s{[i..Length(s)]}));
  end;
  return f(s);
end);
