############################################################################
##
#W  CycPol.gi             GAP package ReflectionGroups          Frank Lübeck
##
##  The files CycPol.g{d,i} contain functions for 'CycPol's: rational
##  functions in one variable whose zeroes and poles are 0 or roots of
##  unity, stored in factorized form (as in the CHEVIE package by Jean
##  Michel for GAP 3).
##
##  A CycPol is stored as a component object with components
##    coeff:     a coefficient (a cyclotomic or a polynomial)
##    valuation: an integer v
##    vcyc:      a list of pairs [r, m], r a rational in [0,1), m a nonzero
##               integer, sorted by [DenominatorRat(r), r]
##  and represents coeff * q^v * Product (q - E(d)^k)^m, r = k/d.
##

BindGlobal("CycPolFamily", NewFamily("CycPolFamily", IsCycPol));
BindGlobal("CycPolType", NewType(CycPolFamily,
                                 IsCycPol and IsComponentObjectRep));

###########################################################################
##
##  <#GAPDoc Label="AsRootOfUnity">
##  <ManSection >
##  <Func Arg="z" Name="AsRootOfUnity" />
##  <Returns>a rational or <K>fail</K></Returns>
##  <Description>
##  For a cyclotomic number <A>z</A> this function returns the rational
##  <M>k/n</M> in <M>[0,1)</M> if <A>z</A> is the root of unity
##  <C>E(n)^k</C>, and <K>fail</K> if <A>z</A> is not a root of unity.
##  <Example>
##  gap> AsRootOfUnity(E(12)^5); AsRootOfUnity(-1); AsRootOfUnity(2);
##  5/12
##  1/2
##  fail
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
InstallGlobalFunction(AsRootOfUnity, function(z)
  local n, k;
  if not IsCyc(z) or z * GaloisCyc(z, -1) <> 1 then
    return fail;
  fi;
  n := Order(z);
  if n = infinity then
    return fail;
  fi;
  k := First([0..n-1], k-> E(n)^k = z);
  return k/n;
end);

##  normal form of the list vcyc
BindGlobal("CYCPOL_Normalize", function(vcyc)
  local res, keys, a, i;
  res := [];
  for a in vcyc do
    a := [a[1] - Int(a[1]), a[2]];
    if a[1] < 0 then
      a[1] := a[1] + 1;
    fi;
    i := PositionProperty(res, x-> x[1] = a[1]);
    if i = fail then
      Add(res, a);
    else
      res[i][2] := res[i][2] + a[2];
    fi;
  od;
  res := Filtered(res, x-> x[2] <> 0);
  keys := List(res, x-> [DenominatorRat(x[1]), x[1]]);
  SortParallel(keys, res);
  return res;
end);

##  creating the object
BindGlobal("CYCPOL_Make", function(coeff, val, vcyc)
  if coeff = 0 then
    vcyc := [];
    val := 0;
  fi;
  return Objectify(CycPolType, rec(coeff := coeff, valuation := val,
                                   vcyc := CYCPOL_Normalize(vcyc)));
end);

##  roots of unity which are roots of a polynomial, given by coefficients
##  (constant term first), returns [vcyc, remaining coefficient list]
BindGlobal("CYCPOL_FindRoots", function(p)
  local vcyc, conductor, testcyc, testall, bounds, tested, try, found, i;
  vcyc := [];
  conductor := l-> Lcm(List(l, Conductor));
  # returns the list of i such that Phi(i)/Phi(Gcd(i,conductor))<=deg pol
  bounds := function(pol)
    local d, cond, f, t, t1, p, tp, pw, pp, prod, res;
    d := Length(pol) - 1;
    if d = 0 then
      return [];
    fi;
    cond := conductor(pol);
    if cond = 1 then
      f := [];
    else
      f := Collected(Factors(cond));
    fi;
    t := [];
    t1 := [];
    for p in f do
      tp := [1];
      pw := p[1];
      while pw <= d do
        Add(tp, pw);
        pw := pw*p[1];
      od;
      Add(t, tp);
      Add(t1, tp*p[1]^p[2]);
    od;
    pp := Filtered(Primes, x-> x <= d+1);
    pp := Difference(pp, List(f, x-> x[1]));
    for p in pp do
      tp := [1, p-1];
      pw := p*(p-1);
      while pw <= d do
        Add(tp, pw);
        pw := pw*p;
      od;
      Add(t, tp);
      Add(t1, List([1..Length(tp)] - 1, i-> p^i));
    od;
    prod := function(l, d)
      local q;
      q := Filtered([1..Length(l[1])], x-> l[1][x] <= d);
      if Length(l) = 1 then
        return List(q, x-> [x]);
      fi;
      return Concatenation(List(q, i-> List(prod(l{[2..Length(l)]},
                       d/l[1][i]), x-> Concatenation([i], x))));
    end;
    if Length(t) = 0 then
      res := [1];
    else
      res := List(prod(t, d), l-> Product([1..Length(l)], i-> t1[i][l[i]]));
    fi;
    res := Union(List(res, DivisorsInt));
    res := Difference(res, tested);
    SortParallel(List(res, x-> x/Length(DivisorsInt(x))), res);
    return res;
  end;
  # find factors Phi_i
  testcyc := function(i)
    local c, qr, found;
    found := false;
    c := CoefficientsOfUnivariatePolynomial(
                       CyclotomicPolynomial(Rationals, i));
    while Length(p) > Length(c) - 1 do
      qr := QuotRemPolList(p, c);
      if ForAll(qr[2], x-> x = 0) then
        Append(vcyc, List(PrimeResidues(i), k-> [k/i, 1]));
        p := qr[1];
        found := true;
      else
        return found;
      fi;
    od;
    return found;
  end;
  # find primitive i-th roots of unity
  testall := function(i)
    local r, z, found;
    found := false;
    for r in PrimeResidues(i) do
      z := E(i)^r;
      while Length(p) > 1 and ValuePol(p, z) = 0 do
        found := true;
        p := QuotRemPolList(p, [-z, 1])[1];
        Add(vcyc, [r/i, 1]);
        if Length(p)-1 < Phi(i)/Phi(Gcd(i, conductor(p))) then
          return found;
        fi;
      od;
    od;
    return found;
  end;
  # first try commonly occuring fields
  tested := [1,2,4,3,6,8,12,5,10,9,18,24,16,20,7,14,15,30,36,28,21,42];
  for i in tested do
    if Length(p) > 1 then
      testcyc(i);
      testall(i);
    fi;
  od;
  # general search, p is in Q(zeta_conductor)[x] so can only have a root
  # in mu_i for i below
  try := bounds(p);
  i := 1;
  while i <= Length(try) do
    Add(tested, try[i]);
    if conductor(p) = 1 then
      found := testcyc(try[i]);
    else
      found := testall(try[i]);
    fi;
    if found then
      try := bounds(p);
      i := 1;
    else
      i := i+1;
    fi;
  od;
  return [vcyc, p];
end);

###########################################################################
##
##  <#GAPDoc Label="CycPol">
##  <ManSection >
##  <Func Arg="p" Name="CycPol" />
##  <Filt Arg="obj" Name="IsCycPol" Type="category" />
##  <Returns>a CycPol</Returns>
##  <Description>
##  A <E>CycPol</E> is a rational function in one variable <M>q</M> whose
##  zeroes and poles are roots of unity or 0, stored in factorized form
##  <M>c q^v \prod (q-\zeta)^{m_\zeta}</M> (where <M>c</M> may also be a
##  polynomial, see below). They are used, for example, for orders
##  of tori, generic degrees and Schur elements.
##  <P/>
##  The argument <A>p</A> can be
##  <List>
##  <Item>a univariate polynomial (or Laurent polynomial) with cyclotomic
##  coefficients; all factors <M>q - \zeta</M> with <M>\zeta</M> a root of
##  unity are found, the remaining factor becomes the coefficient
##  <M>c</M>,</Item>
##  <Item>a cyclotomic number (a constant CycPol),</Item>
##  <Item>a list <C>[c, v, e1, e2, ...]</C> where <C>c</C> is the
##  coefficient, <C>v</C> the valuation, and where an entry <C>ei</C> which
##  is a positive integer <M>d</M> stands for the cyclotomic polynomial
##  <M>\Phi_d</M>, and a rational <M>k/d</M> stands for <M>q-E(d)^k</M>;
##  an entry can also be a pair <C>[k/d, m]</C> standing for
##  <M>(q-E(d)^k)^m</M>.</Item>
##  </List>
##  CycPols can be multiplied, divided (also by and with scalars and powers 
##  with integer exponents), compared and evaluated (see
##  <Ref Meth="Value" Label="for CycPols"/>), but not added. The comparison
##  <C>&lt;</C> is a total ordering which is only meant for sorting. They 
##  are displayed with the cyclotomic polynomials <M>\Phi_d</M> written as
##  <C>Pd</C>, see also <Ref Func="StringCycPol"/>.
##  <P/>
##  <C>Degree(</C><A>p</A><C>)</C> and <C>Valuation(</C><A>p</A><C>)</C> 
##  are the degree and valuation of the CycPol <A>p</A> as rational 
##  function. <C>Valuation(</C><A>p</A><C>, </C><A>z</A><C>)</C> returns 
##  the multiplicity of the zero (or pole, with negative result) 
##  <M>\zeta</M> of <A>p</A>, where <A>z</A> is a rational <M>k/n</M> 
##  standing for <M>\zeta = </M><C>E(</C><M>n</M><C>)^</C><M>k</M> or a 
##  positive integer <M>n</M> standing for <C>E(</C><M>n</M><C>)</C> (so 
##  <A>z</A> = 1 gives the multiplicity of the zero <M>1</M>). 
##  <C>ComplexConjugate(</C><A>p</A><C>)</C> returns the CycPol with 
##  complex conjugate coefficient and zeroes.
##  <Example>
##  gap> q := Indeterminate(Rationals, "q");;
##  gap> p := CycPol(q^7 - q^6 - 2*q^4 + 2*q^3 + q - 1);
##  P1^3P3^2
##  gap> CycPol([3, 2, 1, 2, 2, 8]);
##  3q^2P1P2^2P8
##  gap> CycPol(q^2 + ER(2)*q + 1);
##  P'8
##  gap> CycPol((q-E(3))*(q^2+q+5));
##  (q^2+q+5)P'3
##  gap> Value(p, q);
##  q^7-q^6-2*q^4+2*q^3+q-1
##  gap> p / CycPol([1, 0, 1, 1, 1]);
##  P3^2
##  gap> Degree(p); Valuation(p); Valuation(p, 1);
##  7
##  0
##  3
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
InstallGlobalFunction(CycPol, function(p)
  local vcyc, a, c, v, d, r, k, res;
  if IsCycPol(p) then
    return p;
  elif IsList(p) then
    vcyc := [];
    for a in p{[3..Length(p)]} do
      if IsList(a) then
        Add(vcyc, a);
      elif IsPosInt(a) then
        Append(vcyc, List(PrimeResidues(a), k-> [k/a, 1]));
      else
        Add(vcyc, [a, 1]);
      fi;
    od;
    return CYCPOL_Make(p[1], p[2], vcyc);
  elif IsCyc(p) then
    return CYCPOL_Make(p, 0, []);
  elif IsLaurentPolynomial(p) then
    c := CoefficientsOfLaurentPolynomial(p);
    v := c[2];
    c := c[1];
    if Length(c) = 0 then
      return CYCPOL_Make(0, 0, []);
    elif Length(c) = 1 then
      return CYCPOL_Make(c[1], v, []);
    elif Number(c, x-> x <> 0) = 2 then
      # a binomial a x^s + b x^t
      d := Length(c) - 1;
      r := AsRootOfUnity(-c[1]/c[d+1]);
      if r <> fail then
        return CYCPOL_Make(c[d+1], v, List([0..d-1], i-> [(r+i)/d, 1]));
      fi;
    fi;
    k := c[Length(c)];
    res := CYCPOL_FindRoots(c/k);
    if Length(res[2]) = 1 then
      c := k * res[2][1];
    else
      c := k * UnivariatePolynomial(DefaultField(res[2]), res[2],
                     IndeterminateNumberOfLaurentPolynomial(p));
    fi;
    return CYCPOL_Make(c, v, res[1]);
  fi;
  Error("CycPol: cannot convert ", p);
end);

InstallMethod(\=, IsIdenticalObj, [IsCycPol, IsCycPol],
function(a, b)
  return a!.coeff = b!.coeff and a!.valuation = b!.valuation and
         a!.vcyc = b!.vcyc;
end);

InstallMethod(\<, IsIdenticalObj, [IsCycPol, IsCycPol],
function(a, b)
  if a!.coeff <> b!.coeff then
    return a!.coeff < b!.coeff;
  elif a!.valuation <> b!.valuation then
    return a!.valuation < b!.valuation;
  else
    return a!.vcyc < b!.vcyc;
  fi;
end);

InstallMethod(\*, IsIdenticalObj, [IsCycPol, IsCycPol],
function(a, b)
  return CYCPOL_Make(a!.coeff * b!.coeff, a!.valuation + b!.valuation,
                     Concatenation(a!.vcyc, b!.vcyc));
end);
InstallMethod(\*, [IsCycPol, IsScalar],
function(a, c)
  return CYCPOL_Make(a!.coeff * c, a!.valuation, a!.vcyc);
end);
InstallMethod(\*, [IsScalar, IsCycPol],
function(c, a)
  return CYCPOL_Make(c * a!.coeff, a!.valuation, a!.vcyc);
end);

InstallMethod(InverseOp, [IsCycPol],
function(a)
  return CYCPOL_Make(1/a!.coeff, -a!.valuation,
                     List(a!.vcyc, x-> [x[1], -x[2]]));
end);
InstallMethod(OneOp, [IsCycPol], a-> CYCPOL_Make(1, 0, []));

InstallMethod(\/, IsIdenticalObj, [IsCycPol, IsCycPol],
function(a, b)
  return a * InverseOp(b);
end);
InstallMethod(\/, [IsCycPol, IsScalar],
function(a, c)
  return CYCPOL_Make(a!.coeff / c, a!.valuation, a!.vcyc);
end);
InstallMethod(\/, [IsScalar, IsCycPol],
function(c, a)
  return c * InverseOp(a);
end);

InstallMethod(\^, [IsCycPol, IsInt],
function(a, n)
  if n = 0 then
    return OneOp(a);
  fi;
  return CYCPOL_Make(a!.coeff^n, n * a!.valuation,
                     List(a!.vcyc, x-> [x[1], n*x[2]]));
end);

InstallOtherMethod(ComplexConjugate, [IsCycPol],
function(a)
  return CYCPOL_Make(ComplexConjugate(a!.coeff), a!.valuation,
                     List(a!.vcyc, x-> [1 - x[1], x[2]]));
end);

InstallOtherMethod(Degree, "for CycPols", [IsCycPol],
function(a)
  local d;
  d := a!.valuation + Sum(a!.vcyc, x-> x[2]);
  if IsPolynomial(a!.coeff) then
    d := d + DegreeOfLaurentPolynomial(a!.coeff);
  fi;
  return d;
end);

InstallOtherMethod(Valuation, "for CycPols", [IsCycPol], a-> a!.valuation);

InstallOtherMethod(Valuation, "for CycPols and a root of unity",
                   [IsCycPol, IsRat],
function(a, d)
  if IsInt(d) and d <> 0 then
    d := 1/d;
  fi;
  d := d - Int(d);
  return Sum(Filtered(a!.vcyc, x-> x[1] = d), x-> x[2]);
end);

###########################################################################
##
##  <#GAPDoc Label="CycPolValue">
##  <ManSection >
##  <Meth Arg="p, x" Name="Value" Label="for CycPols"/>
##  <Oper Arg="p, e" Name="EnnolaTwist" />
##  <Oper Arg="p, n" Name="DescentOfScalars" />
##  <Func Arg="p1, p2, ..." Name="LcmCycPol" />
##  <Returns>a value, a CycPol</Returns>
##  <Description>
##  <Ref Meth="Value" Label="for CycPols"/> evaluates the CycPol <A>p</A>
##  at <A>x</A>, which can be a number, an indeterminate, or any ring
##  element for which the expression makes sense. <P/>
##
##  For a root of unity <A>e</A> <Ref Oper="EnnolaTwist"/> returns the
##  CycPol of <M>p(e q)</M>, and for an integer <A>n</A>
##  <Ref Oper="DescentOfScalars"/> returns the CycPol of <M>p(q^n)</M>.
##  <Ref Func="LcmCycPol"/> returns the least common multiple of
##  CycPols (with coefficient 1).
##  <Example>
##  gap> p := CycPol([1, 0, 1, 2, 3]);
##  P1P2P3
##  gap> Value(p, 2);
##  21
##  gap> EnnolaTwist(p, -1);
##  P1P2P6
##  gap> DescentOfScalars(p, 2);
##  P1P2P3P4P6
##  gap> LcmCycPol(CycPol([1,0,1,1,2]), CycPol([1,0,1,2,2,4]));
##  P1^2P2^2P4
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
InstallOtherMethod(Value, "for CycPols", [IsCycPol, IsObject],
function(a, x)
  local res, byd, d, t, q, f;
  res := x^a!.valuation;
  byd := [];
  for t in a!.vcyc do
    d := DenominatorRat(t[1]);
    if not IsBound(byd[d]) then
      byd[d] := [];
    fi;
    Add(byd[d], t);
  od;
  q := Indeterminate(Cyclotomics, "q");
  for d in [1..Length(byd)] do
    if IsBound(byd[d]) then
      if ForAll(byd[d], t-> t[2] > 0) then
        # rational factors if possible
        f := Product(byd[d], t-> (q - E(d)^NumeratorRat(t[1]))^t[2]);
        res := res * Value(f, x);
      else
        res := res * Product(byd[d], t->
                        (x - E(d)^NumeratorRat(t[1]))^t[2]);
      fi;
    fi;
  od;
  if IsPolynomial(a!.coeff) then
    return Value(a!.coeff, x) * res;
  fi;
  return a!.coeff * res;
end);

InstallMethod(EnnolaTwist, [IsCycPol, IsCyc],
function(a, e)
  local r;
  r := AsRootOfUnity(e);
  return CYCPOL_Make(a!.coeff * e^Degree(a), a!.valuation,
                     List(a!.vcyc, x-> [x[1] - r, x[2]]));
end);

InstallMethod(DescentOfScalars, [IsCycPol, IsInt],
function(a, n)
  local vcyc, c, coeff, val;
  if n = 0 then
    return CycPol(Value(a, 1));
  elif n > 0 then
    vcyc := Concatenation(List(a!.vcyc, x-> List(x[1]/n + [0..n-1]/n,
                                                 r-> [r, x[2]])));
    return CYCPOL_Make(a!.coeff, n * a!.valuation, vcyc);
  fi;
  val := n * a!.valuation + n * Sum(a!.vcyc, x-> x[2]);
  coeff := a!.coeff * (-1)^Sum(a!.vcyc, x-> x[2]);
  c := Sum(a!.vcyc, y-> y[1]*y[2]);
  coeff := coeff * E(DenominatorRat(c))^NumeratorRat(c);
  vcyc := Concatenation(List(a!.vcyc, x-> List(x[1]/n + [0..-n-1]/(-n),
                                               r-> [r, x[2]])));
  return CYCPOL_Make(coeff, val, vcyc);
end);

InstallGlobalFunction(LcmCycPol, function(arg...)
  local res, p, all, t, i;
  if Length(arg) = 1 and IsList(arg[1]) then
    arg := arg[1];
  fi;
  res := arg[1];
  for p in arg{[2..Length(arg)]} do
    all := ShallowCopy(res!.vcyc);
    for t in p!.vcyc do
      i := PositionProperty(all, x-> x[1] = t[1]);
      if i = fail then
        Add(all, t);
      else
        all[i] := [t[1], Maximum(all[i][2], t[2])];
      fi;
    od;
    res := CYCPOL_Make(1, Maximum(res!.valuation, p!.valuation), all);
  od;
  return res;
end);

###########################################################################
##
##  <#GAPDoc Label="StringCycPol">
##  <ManSection >
##  <Func Arg="p" Name="StringCycPol" />
##  <Func Arg="d" Name="PhiDecompositions" />
##  <Var Name="CYCPOL_SPECIAL_FACTORS" />
##  <Returns>a string, a list</Returns>
##  <Description>
##  <Ref Func="StringCycPol"/> returns the string which is used to display
##  the CycPol <A>p</A>. With the option <C>TeX</C> it returns a &TeX;
##  string, the option <C>vname</C> can be set to a string which is used
##  as name of the variable (default <C>"q"</C>), with the option
##  <C>expand</C> the factors are shown as polynomials.
##  <P/>
##  The factors <M>\Phi_d</M> are shown as <C>Pd</C>, other factors
##  <M>q - \zeta</M> with <M>\zeta</M> a primitive <M>d</M>-th root of
##  unity are collected to certain factors of <M>\Phi_d</M> with special
##  names, if possible. These factors are given by <Ref
##  Func="PhiDecompositions"/>: the first entry is the list
##  <C>PrimeResidues(d)</C> (for <M>\Phi_d</M>), the further entries are
##  pairs of a list of exponents <M>k</M> (for the factor
##  <M>\prod_k (q-E(d)^k)</M>) and a name. These are taken from the list
##  <Ref Var="CYCPOL_SPECIAL_FACTORS"/> if it has an entry for <M>d</M>
##  (by default for <M>d = 8, 12, 24</M> these are the factors
##  <M>\Phi_d', \Phi_d''</M> as in <Cite Key="Car85" Where="p.489"/>,
##  relevant for Suzuki and Ree groups), otherwise for <M>d</M> with a
##  primitive root <M>r</M> modulo <M>d</M> the factors for the even and
##  odd powers of <M>r</M> are used. The user can change
##  or extend <Ref Var="CYCPOL_SPECIAL_FACTORS"/> (before the first use
##  of the corresponding <M>d</M>).
##  <Example>
##  gap> p := CycPol([1, 0, 3/8, 5/8, 1/3, 1/12, 11/12]);
##  P'3P'8P'12
##  gap> StringCycPol(p : TeX);
##  "\\Phi'_3\\Phi'_8\\Phi'_{12}"
##  gap> StringCycPol(CycPol([1,1,2,2,3]) : vname := "x");
##  "xP2^2P3"
##  gap> PhiDecompositions(8);
##  [ [ 1, 3, 5, 7 ], [ [ 3, 5 ], "'" ], [ [ 1, 7 ], "''" ] ]
##  gap> PhiDecompositions(9);
##  [ [ 1, 2, 4, 5, 7, 8 ], [ [ 1, 4, 7 ], "'" ], [ [ 2, 8, 5 ], "''" ] ]
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
InstallValue(CYCPOL_SPECIAL_FACTORS, []);
CYCPOL_SPECIAL_FACTORS[8] := [ [[3,5], "'"], [[1,7], "''"] ];
CYCPOL_SPECIAL_FACTORS[12] := [ [[1,11], "'"], [[5,7], "''"] ];
CYCPOL_SPECIAL_FACTORS[24] := [ [[5,11,13,19], "'"], [[1,7,17,23], "''"] ];

BindGlobal("CYCPOL_DECOMPOSITIONS", []);
InstallGlobalFunction(PhiDecompositions, function(d)
  local dec, r, phi;
  if not IsBound(CYCPOL_DECOMPOSITIONS[d]) then
    dec := [PrimeResidues(d)];
    if IsBound(CYCPOL_SPECIAL_FACTORS[d]) then
      Append(dec, CYCPOL_SPECIAL_FACTORS[d]);
    elif d > 2 then
      r := PrimitiveRootMod(d);
      if r <> fail then
        phi := [0, 2..Phi(d)-2];
        Append(dec, [[List(phi, i-> r^i mod d), "'"],
                     [List(phi+1, i-> r^i mod d), "''"]]);
      fi;
    fi;
    CYCPOL_DECOMPOSITIONS[d] := dec;
  fi;
  return CYCPOL_DECOMPOSITIONS[d];
end);

##  string for a power
BindGlobal("CYCPOL_Power", function(s, n, TeX)
  if n = 1 then
    return s;
  elif TeX then
    return Concatenation(s, "^", TeXBracket(n));
  else
    return Concatenation(s, "^", String(n));
  fi;
end);

InstallGlobalFunction(StringCycPol, function(a)
  local TeX, expand, var, x, res, byd, d, t, v, dec, n, k, r, s, c, i;
  TeX := ValueOption("TeX") = true;
  expand := ValueOption("expand") = true;
  var := ValueOption("vname");
  if var = fail then
    var := "q";
  fi;
  x := Indeterminate(Cyclotomics, var);
  res := "";
  byd := [];
  for t in a!.vcyc do
    d := DenominatorRat(t[1]);
    if not IsBound(byd[d]) then
      byd[d] := [];
    fi;
    Add(byd[d], t);
  od;
  for d in [1..Length(byd)] do
    if IsBound(byd[d]) then
      if d = 1 then
        # only the root 1 (stored as 0)
        v := [byd[1][1][2]];
      else
        v := 0 * [1..d];
        for t in byd[d] do
          v[NumeratorRat(t[1])] := t[2];
        od;
      fi;
      dec := PhiDecompositions(d);
      for i in [1..Length(dec)] do
        if i = 1 then
          r := dec[1];
        else
          r := dec[i][1];
        fi;
        if d = 1 then
          r := [1];
        fi;
        n := Minimum(v{r});
        if n <= 0 then
          n := Maximum(v{r});
          if n >= 0 then
            n := 0;
          fi;
        fi;
        if n <> 0 then
          v{r} := v{r} - n;
          if expand then
            if i = 1 then
              c := CyclotomicPolynomial(Rationals, d);
            else
              c := Product(r, k-> x - E(d)^k);
            fi;
            s := Concatenation("(", String(Value(c, x)), ")");
          elif i = 1 then
            if TeX then
              s := Concatenation("\\Phi_", TeXBracket(d));
            else
              s := Concatenation("P", String(d));
            fi;
          else
            if TeX then
              s := Concatenation("\\Phi", dec[i][2], "_", TeXBracket(d));
            else
              s := Concatenation("P", dec[i][2], String(d));
            fi;
          fi;
          Append(res, CYCPOL_Power(s, n, TeX));
        fi;
      od;
      # remaining single factors
      for k in [1..d-1] do
        if v[k] <> 0 then
          if TeX then
            s := Concatenation("(", var, "-",
                               CHEVIE_FormatRootOfUnity(E(d)^k, true), ")");
          else
            if k = 1 then
              s := Concatenation("(", var, "-E(", String(d), "))");
            else
              s := Concatenation("(", var, "-E(", String(d), ")^", 
                                 String(k), ")");
            fi;
          fi;
          Append(res, CYCPOL_Power(s, v[k], TeX));
        fi;
      od;
    fi;
  od;
  # the monomial
  if a!.valuation <> 0 then
    res := Concatenation(CYCPOL_Power(var, a!.valuation, TeX), res);
  fi;
  # the coefficient
  c := a!.coeff;
  if IsPolynomial(c) and not IsConstantRationalFunction(c) then
    c := Concatenation("(", String(Value(c, x)), ")");
    res := Concatenation(c, res);
  elif c = 1 then
    if res = "" then
      res := "1";
    fi;
  elif c = -1 then
    if res = "" then
      res := "-1";
    else
      res := Concatenation("-", res);
    fi;
  else
    c := String(c);
    if res <> "" and ('+' in c or '-' in c{[2..Length(c)]}) then
      c := Concatenation("(", c, ")");
    fi;
    res := Concatenation(c, res);
  fi;
  return res;
end);

InstallMethod(String, [IsCycPol], a-> StringCycPol(a));
InstallMethod(ViewString, [IsCycPol], a-> StringCycPol(a));
InstallMethod(ViewObj, [IsCycPol], function(a)
  Print(StringCycPol(a));
end);
InstallMethod(PrintString, [IsCycPol], function(a)
  local l;
  l := Concatenation([a!.coeff, a!.valuation], a!.vcyc);
  return Concatenation("CycPol(", PrintString(l), ")");
end);
InstallMethod(PrintObj, [IsCycPol], function(a)
  Print(PrintString(a));
end);
