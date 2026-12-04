############################################################################
##  
#W  Hecke.gi              GAP package ReflectionGroups          Frank Lübeck
##  
##  The files Hecke.g{d,i} contain the character tables of Iwahori-Hecke
##  algebras of finite Coxeter groups and the class polynomials of basis
##  elements T_w.
##  

###########################################################################
##  
##  <#GAPDoc Label="HeckeParameters">
##  <ManSection >
##  <Func Arg="W, para" Name="HeckeParameters" />
##  <Func Arg="x" Name="GetSquareRoot" />
##  <Returns>a list of pairs, a square root or <K>fail</K></Returns>
##  <Description>
##  The Iwahori-Hecke algebra <M>H</M> of a finite Coxeter group <A>W</A> 
##  with Coxeter generators <M>s_1, \ldots, s_n</M> is defined over a 
##  commutative ring with elements <M>u_{i,0}, u_{i,1}</M>; it has a basis 
##  <M>T_w, w \in W</M>, with <M>T_w T_s = T_{ws}</M> if <M>l(ws) > 
##  l(w)</M>, and <M>(T_{s_i} - u_{i,0})(T_{s_i} - u_{i,1}) = 0</M>. The 
##  parameters must be equal for conjugate generators.
##  <P/>
##  In functions of this package the parameters <A>para</A> can be given 
##  as one ring element <M>q</M>, this stands for <M>u_{i,0} = q, u_{i,1} 
##  = -1</M> for all <M>i</M>, or as a list of length <M>n</M> whose 
##  entries are either ring elements <M>q_i</M> (standing for 
##  <M>u_{i,0} = q_i, u_{i,1} = -1</M>) or pairs 
##  <C>[</C><M>u_{i,0}, u_{i,1}</M><C>]</C>.
##  <Ref Func="HeckeParameters"/> returns the list of pairs for these 
##  arguments. 
##  <P/>
##  Some character values need square roots of the <M>-u_{i,0}/u_{i,1}</M>,
##  these can be given as further argument in the functions below. 
##  Otherwise <Ref Func="GetSquareRoot"/> is used, which can find square 
##  roots of rationals, roots of unity and of monomials with such 
##  coefficients, and returns <K>fail</K> otherwise.
##  <Example>
##  gap> W := CoxeterGroup("B", 2);;
##  gap> HeckeParameters(W, 3);
##  [ [ 3, -1 ], [ 3, -1 ] ]
##  gap> x := Indeterminate(Rationals, "x");; y := Indeterminate(Rationals, "y");;
##  gap> HeckeParameters(W, [x, [y, -1]]);
##  [ [ x, -1 ], [ y, -1 ] ]
##  gap> GetSquareRoot(4*x^6); GetSquareRoot(2); GetSquareRoot(x+1);
##  2*x^3
##  E(8)-E(8)^3
##  fail
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
InstallGlobalFunction(HeckeParameters, function(W, para)
  local n, res, m, i, j, cl, c;
  n := Length(CoxeterGenerators(W));
  if not IsList(para) or (Length(para) = 2 and n <> 2 and 
                          not IsList(para[1])) then
    para := ListWithIdenticalEntries(n, para);
  fi;
  if Length(para) <> n then
    Error("HeckeParameters: need one parameter for each generator");
  fi;
  res := List(para, function(a)
    if IsList(a) then
      return a;
    else
      return [a, -One(a)];
    fi;
  end);
  # check that conjugate generators have the same parameters
  m := CoxeterMatrix(W);
  for i in [1..n] do
    for j in [1..n] do
      if i <> j and m[i][j] mod 2 = 1 and res[i] <> res[j] then
        Error("HeckeParameters: parameters must be equal for conjugate ",
              "generators");
      fi;
    od;
  od;
  return res;
end);

InstallGlobalFunction(GetSquareRoot, function(x)
  local r, c;
  if IsRat(x) then
    return Sqrt(x);
  elif IsCyc(x) then
    r := AsRootOfUnity(x);
    if r <> fail then
      return E(2*DenominatorRat(r))^NumeratorRat(r);
    fi;
    return fail;
  elif IsLaurentPolynomial(x) then
    c := CoefficientsOfLaurentPolynomial(x);
    if Number(c[1], a-> a <> 0) = 1 and Length(c[1]) = 1 and 
       c[2] mod 2 = 0 then
      r := GetSquareRoot(c[1][1]);
      if r = fail then
        return fail;
      fi;
      return r * IndeterminateOfUnivariateRationalFunction(x)^(c[2]/2);
    fi;
  fi;
  return fail;
end);

###########################################################################
##  
##  <#GAPDoc Label="HeckeCharacterTable">
##  <ManSection >
##  <Func Arg="W, para[, sqrtpara]" Name="HeckeCharacterTable" />
##  <Attr Arg="tbl" Name="HeckeCharacterTableParameters" />
##  <Attr Arg="tbl" Name="HeckeCharacterTableRootParameters" />
##  <Returns>a character table</Returns>
##  <Description>
##  For a finite Coxeter group <A>W</A> with known reflection type and 
##  parameters <A>para</A> as described in <Ref Func="HeckeParameters"/> 
##  this function returns the character table of the corresponding 
##  Iwahori-Hecke algebra. This contains the values of the irreducible 
##  characters (in the ordering of <Ref Attr="CharacterParameters" 
##  Label="for reflection groups"/>) on the basis elements <M>T_w</M> for 
##  <M>w</M> the representatives of minimal length in the conjugacy classes
##  given by <Ref Attr="WordsClassRepresentatives"/>. The optional 
##  argument <A>sqrtpara</A> is a list of square roots of the 
##  <M>-u_{i,0}/u_{i,1}</M> (see <Ref Func="HeckeParameters"/>), they 
##  are needed for some characters of the types <M>E_7, E_8, H_3, H_4</M>,
##  and of the types <M>G_2</M> and <M>I_2(m)</M> (<M>m</M> even) if the 
##  normalized parameters <M>q_1, q_2</M> of the two generators are 
##  different (for <M>G_2</M> also not needed if one is the cube of the 
##  other).
##  <P/>
##  The result is a character table object of &GAP; (not of a group). The
##  attributes <Ref Attr="HeckeCharacterTableParameters"/> and <Ref 
##  Attr="HeckeCharacterTableRootParameters"/> of the table are the 
##  parameters in the form returned by <Ref Func="HeckeParameters"/> and 
##  the list of the used square roots (with unbound entries if a square 
##  root is not known). The tables are cached, a second call with the same
##  group and parameters returns the same table.
##  <Example>
##  gap> W := CoxeterGroup("G", 2);;
##  gap> x := Indeterminate(Rationals, "x");; y := Indeterminate(Rationals, "y");;
##  gap> t := HeckeCharacterTable(W, [x^2, y^2], [x, y]);;
##  gap> List(Irr(t), ValuesOfClassFunction)[5];
##  [ 2, y^2-1, x^2-1, x*y, -x^2*y^2, -2*x^3*y^3 ]
##  gap> t := HeckeCharacterTable(CoxeterGroup("A", 2), [[x, y], [x, y]]);;
##  gap> Display(t);
##  H(A2)
##  
##       2  1   1   .
##       3  1   .   1
##  
##         1a  2a  3a
##  
##  111     1   y y^2
##  21      2 x+y x*y
##  3       1   x x^2
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
InstallMethod(CHEVIE_HeckeCharacterTables, [CanCoxeterGenerators], W-> []);

InstallGlobalFunction(HeckeCharacterTable, function(W, para, sqrtpara...)
  local type, n, q, r, cache, pos, irrs, t, irr, a, words, fac, sizes, ci, 
        tbl, i, w;
  type := CHEVIE_FiniteTypeOrFail(W);
  if type = fail or not CanCoxeterGenerators(W) then
    Error("HeckeCharacterTable: W must be a finite Coxeter group with ",
          "known type");
  fi;
  para := HeckeParameters(W, para);
  n := Length(para);
  # normalized parameters and square roots
  q := List(para, p-> -p[1]/p[2]);
  r := [];
  if Length(sqrtpara) > 0 then
    for i in [1..n] do
      if IsBound(sqrtpara[1][i]) then
        r[i] := sqrtpara[1][i];
      fi;
    od;
  else
    for i in [1..n] do
      a := GetSquareRoot(q[i]);
      if a <> fail then
        r[i] := a;
      fi;
    od;
  fi;
  # tables are cached for each group, parameters and square roots
  cache := CHEVIE_HeckeCharacterTables(W);
  pos := PositionProperty(cache, c-> c[1] = para and c[2] = r);
  if pos <> fail then
    return cache[pos][3];
  fi;
  irrs := [];
  for t in type do
    a := [];
    for i in [1..Length(t.indices)] do
      if IsBound(r[t.indices[i]]) then
        a[i] := r[t.indices[i]];
      fi;
    od;
    Add(irrs, TypeData("HeckeCharTable", t, q{t.indices}, a));
  od;
  # tensor products of the tables of the components (entries can be a
  # mixture of cyclotomics and rational functions, so no KroneckerProduct)
  irr := [[One(q[1])]];
  for a in irrs do
    irr := Concatenation(List(irr, x-> List(a, y-> 
               Concatenation(List(x, c-> c*y)))));
  od;
  # from normalized parameters to the given ones
  words := WordsClassRepresentatives(W);
  fac := List(words, w-> Product(w, s-> -para[s][2], One(q[1])));
  irr := List(irr, row-> List([1..Length(row)], j-> row[j]*fac[j]));
  ci := CHEVIE_ClassInfos(W);
  sizes := CHEVIE_CombineComponents(ci, c-> c.classes, Product);
  tbl := rec(
    UnderlyingCharacteristic := 0,
    Size := Size(W),
    SizesConjugacyClasses := sizes,
    SizesCentralizers := List(sizes, x-> Size(W)/x),
    OrdersClassRepresentatives := 
             List(CHEVIE_DataConjugacyClasses(W), c-> Order(Representative(c))),
    Identifier := Concatenation("H(", ReflectionName(W), ")"),
    ClassParameters := ClassParameters(W),
    CharacterParameters := CharacterParameters(W),
    CharacterNames := CharacterNames(W),
    InfoText := "character table of an Iwahori-Hecke algebra"
  );
  ConvertToCharacterTableNC(tbl);
  SetIrr(tbl, List(irr, x-> ClassFunction(tbl, x)));
  SetHeckeCharacterTableParameters(tbl, para);
  SetHeckeCharacterTableRootParameters(tbl, r);
  Add(cache, [para, r, tbl]);
  return tbl;
end);

###########################################################################
##  
##  <#GAPDoc Label="HeckeClassPolynomials">
##  <ManSection >
##  <Func Arg="W, para, w" Name="HeckeClassPolynomials" />
##  <Func Arg="W, para, w[, sqrtpara]" Name="HeckeCharacterValues" />
##  <Returns>a list</Returns>
##  <Description>
##  For a finite Coxeter group <A>W</A> with known type, parameters 
##  <A>para</A> as in <Ref Func="HeckeParameters"/> and an element 
##  <A>w</A> of <A>W</A> (or a Coxeter word for it, see <Ref 
##  Oper="CoxeterWord" Label="for a list"/>, or its list of indices), <Ref 
##  Func="HeckeClassPolynomials"/> returns the class polynomials of 
##  <M>T_w</M>, that is the list of coefficients <M>f_C</M> such that 
##  <M>\chi(T_w) = \sum_C f_C \chi(T_{w_C})</M> for all characters
##  <M>\chi</M> of the Iwahori-Hecke algebra, where <M>w_C</M> are the 
##  class representatives given by <Ref Attr="WordsClassRepresentatives"/>
##  (these have minimal length in their classes). This uses the algorithm 
##  of Geck and Pfeiffer, see <Cite Key="GP00"/>. The conjugacy
##  classes of elements are identified with <C>PositionConjugacyClass</C>
##  from the <Package>CCTab</Package> package. Note that the number of 
##  terms in the computation grows quickly with the length of <A>w</A>, for
##  random elements of <M>W(E_8)</M> this can take minutes.
##  <P/>
##  <Ref Func="HeckeCharacterValues"/> returns the list of values 
##  <M>\chi(T_w)</M> of all irreducible characters.
##  <Example>
##  gap> W := CoxeterGroup("A", 2);;
##  gap> q := Indeterminate(Rationals, "q");;
##  gap> HeckeClassPolynomials(W, q, LongestCoxeterElement(W));
##  [ 0, q, q-1 ]
##  gap> HeckeCharacterValues(W, q, [1,2,1]);
##  [ -1, 0, q^3 ]
##  gap> W := CoxeterGroup("B", 3);;
##  gap> w := LongestCoxeterElement(W);;
##  gap> HeckeCharacterValues(W, q, w) = 
##  >    HeckeCharacterValues(W, q, CoxeterWord(W, w));
##  true
##  gap> HeckeCharacterValues(W, q, w){[1..4]};
##  [ q^3, -3*q^4, 3*q^3, -1 ]
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
InstallGlobalFunction(HeckeClassPolynomials, function(W, para, w)
  local gens, minl, zero, min, orb, h, maxl, top, rest, x, c, p, o, n, 
        e, cf, ln, k, i;
  para := HeckeParameters(W, para);
  gens := CoxeterGenerators(W);
  n := Length(gens);
  if IsList(w) or IsCoxeterWord(w) then
    w := ElementCoxeterWord(W, w);
  fi;
  minl := List(WordsClassRepresentatives(W), Length);
  zero := Zero(para[1][1]);
  min := List(minl, x-> zero);
  # If x is not of minimal length in its class there exists y conjugate 
  # by cyclic shifts to x and a Coxeter generator s such that 
  # l(sys) = l(y)-2 (Geck-Pfeiffer). Then T_x has the same character
  # values as T_y = T_sys T_s^2 = -u0*u1 T_sys + (u0+u1) T_sy. 
  # Returns [[sys, sy], [-u0*u1, u0+u1]].
  orb := function(x)
    local orbit, seen, k, y, s, sy, sys, u;
    orbit := [x];
    seen := [x];
    k := 1;
    while k <= Length(orbit) do
      y := orbit[k];
      k := k+1;
      for s in [1..n] do
        if IsLeftDescending(W, y, s) then
          sy := gens[s] * y;
          sys := sy * gens[s];
          if IsLeftDescending(W, sy^-1, s) then 
            u := para[s];
            return [[sys, sy], [-u[1]*u[2], u[1]+u[2]]];
          elif not sys in seen then 
            Add(orbit, sys);
            AddSet(seen, sys);
          fi;
        fi; 
      od;
    od;
    Error("HeckeClassPolynomials: Geck-Kim-Pfeiffer theory");
  end;
  # the current element as lists of elements, coefficients and lengths
  h := [[w], [One(zero)], [CoxeterLength(W, w)]];
  while Length(h[1]) > 0 do
    # replace the terms of maximal length
    maxl := Maximum(h[3]);
    top := Positions(h[3], maxl);
    rest := Difference([1..Length(h[1])], top);
    e := h[1]{rest};
    cf := h[2]{rest};
    ln := h[3]{rest};
    for i in top do
      x := h[1][i];
      c := h[2][i];
      p := CHEVIE_PositionClass(W, x);
      if minl[p] = maxl then 
        min[p] := min[p] + c;
      else 
        o := orb(x);
        Append(e, o[1]);
        Append(cf, o[2] * c);
        Append(ln, [maxl-2, maxl-1]);
      fi;
    od;
    # collect coefficients of equal elements
    k := [1..Length(e)];
    SortParallel(e, k);
    h := [[], [], []];
    for i in [1..Length(e)] do
      if i > 1 and e[i] = e[i-1] then
        h[2][Length(h[2])] := h[2][Length(h[2])] + cf[k[i]];
      else
        Add(h[1], e[i]);
        Add(h[2], cf[k[i]]);
        Add(h[3], ln[k[i]]);
      fi;
    od;
    i := Filtered([1..Length(h[1])], j-> not IsZero(h[2][j]));
    h := [h[1]{i}, h[2]{i}, h[3]{i}];
  od;
  return min;
end);

InstallGlobalFunction(HeckeCharacterValues, function(W, para, w, sqrtpara...)
  local tbl;
  tbl := CallFuncList(HeckeCharacterTable, Concatenation([W, para], 
                                                         sqrtpara));
  return List(Irr(tbl), ValuesOfClassFunction) * 
         HeckeClassPolynomials(W, para, w);
end);
