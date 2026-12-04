############################################################################
##
#W  ReflCoset.gi          GAP package ReflectionGroups          Frank Lübeck
##
##  The files ReflCoset.g{d,i} contain functions for reflection cosets, in
##  particular for Coxeter cosets.
##

###########################################################################
##
##  <#GAPDoc Label="ReflectionCoset">
##  <ManSection >
##  <Func Arg="W[, phi]" Name="ReflectionCoset" />
##  <Filt Arg="WF" Name="IsReflectionCoset" />
##  <Attr Arg="WF" Name="ReducedRepresentative" />
##  <Attr Arg="WF" Name="CosetRepresentativeMatrix" />
##  <Meth Arg="WF" Name="ReflectionGroup" Label="for reflection cosets"/>
##  <Returns>a reflection coset, a permutation, a matrix, a group</Returns>
##  <Description>
##  Let <A>W</A> be a finite Coxeter group in <Ref Filt="IsPermutingRoots"/>
##  (for example constructed with <Ref Func="CoxeterGroup" Label="for
##  series and rank"/>) with reflection representation on <M>V</M>. A
##  <E>Coxeter coset</E> is a coset <M>W\phi</M> where <M>\phi</M> is an
##  element of finite order in <M>GL(V)</M> which normalizes <A>W</A> and
##  its set of roots.
##  <P/>
##  The optional argument <A>phi</A> describes <M>\phi</M> either as a
##  matrix (acting from the right on row vectors of <M>V</M>) or as a
##  permutation of the roots (of the reflection parent of <A>W</A>). In the
##  second case the matrix of <M>\phi</M> is the matrix which maps the roots
##  as given by the permutation and which is the identity on the common 
##  kernel of the coroots of <A>W</A> (for semisimple 
##  <A>W</A> it is sufficient to give the images of the simple roots, the 
##  permutation of all roots is induced by this matrix). The default for <A>phi</A> is the
##  identity.
##  <P/>
##  The result is a right coset of <A>W</A> in the sense of &GAP; (see
##  <Ref BookName="Reference" Func="RightCoset"/>) in the filter
##  <Ref Filt="IsReflectionCoset"/>. Its representative <Ref
##  Attr="ReducedRepresentative"/> is the unique element in the coset which
##  maps the simple roots of <A>W</A> to positive roots, as permutation of
##  the roots. Its matrix is <Ref Attr="CosetRepresentativeMatrix"/>.
##  <Example><![CDATA[
##  gap> W := CoxeterGroup("A", 3);;
##  gap> WF := ReflectionCoset(W, (1,3));
##  <reflection coset of type 2A3>
##  gap> ReducedRepresentative(WF);
##  (1,3)(4,5)(7,9)(10,11)
##  gap> CosetRepresentativeMatrix(WF);
##  [ [ 0, 0, 1 ], [ 0, 1, 0 ], [ 1, 0, 0 ] ]
##  gap> Size(WF);
##  24
##  gap> WF := ReflectionCoset(W, -IdentityMat(3));
##  <reflection coset of type 2A3>
##  gap> CosetRepresentativeMatrix(WF);
##  [ [ 0, 0, 1 ], [ 0, 1, 0 ], [ 1, 0, 0 ] ]
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
###########################################################################
##
##  <#GAPDoc Label="ReducedInRightCoset">
##  <ManSection >
##  <Oper Arg="W, x" Name="ReducedInRightCoset" />
##  <Returns>a permutation</Returns>
##  <Description>
##  Let <A>W</A> be a finite Coxeter group in <Ref 
##  Filt="IsPermutingRoots"/> and <A>x</A> a permutation of the roots of 
##  the reflection parent of <A>W</A> which normalizes the set of roots of
##  <A>W</A> (for example an element of the parent group). This operation
##  returns the unique element <M>y</M> of the coset <A>W</A><A>x</A> which
##  maps all simple roots of <A>W</A> to positive roots. For <A>x</A> in
##  the parent group, <M>y</M> is the element of minimal length in the
##  coset (see also <Ref Oper="ReducedRightCosetRepresentative"/>).
##  <Example><![CDATA[
##  gap> W := CoxeterGroup("A", 3);;
##  gap> H := ReflectionSubgroup(W, [1, 3]);;
##  gap> w := LongestCoxeterElement(W);;
##  gap> y := ReducedInRightCoset(H, w);;
##  gap> CoxeterWord(W, y);
##  <2132>
##  gap> ReducedInRightCoset(W, w);
##  ()
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
InstallMethod(ReducedInRightCoset, [CanIsLeftDescending, IsPerm],
function(W, x)
  local inc, N, gens, i;
  inc := GeneratingRootsInclusion(W);
  N := NrPositiveRoots(PermRootParent(W));
  gens := GeneratingReflections(W);
  i := First([1..Length(inc)], i-> inc[i]^x > N);
  while i <> fail do
    x := gens[i] * x;
    i := First([1..Length(inc)], i-> inc[i]^x > N);
  od;
  return x;
end);

InstallGlobalFunction(ReflectionCoset, function(W, phi...)
  local P, rtsP, x, F0, B, inc, im, y, WF;
  if not (IsPermutingRoots(W) and CanSimpleRoots(W)) then
    Error("ReflectionCoset: currently only implemented for finite ",
          "Coxeter groups permuting roots");
  fi;
  P := PermRootParent(W);
  rtsP := Roots(P);
  inc := RootsInclusion(W);
  if Length(phi) = 0 then
    x := ();
    F0 := IdentityMat(LieRank(W));
  elif IsPerm(phi[1]) then
    x := phi[1];
    if OnSets(Set(inc), x) <> Set(inc) then
      Error("ReflectionCoset: the permutation must normalize the roots");
    fi;
    if NrGeneratingRoots(W) = 0 then
      F0 := IdentityMat(LieRank(W));
    else
      B := BasisForReflectionRepresentation(W);
      im := List(B.roots, i-> rtsP[inc[i]^x]);
      Append(im, B.ext);
      F0 := B.inverse * im;
      # the permutation of all roots induced by F0
      im := List(rtsP, r-> PositionRoot(P, r * F0));
      if fail in im then
        Error("ReflectionCoset: the permutation does not define an ",
              "automorphism of the roots");
      fi;
      x := PermList(im);
    fi;
  else
    F0 := phi[1];
    im := List(rtsP, r-> PositionRoot(P, r * F0));
    if fail in im then
      Error("ReflectionCoset: the matrix must normalize the roots");
    fi;
    x := PermList(im);
    if OnSets(Set(inc), x) <> Set(inc) then
      Error("ReflectionCoset: the matrix must normalize the roots");
    fi;
  fi;
  y := ReducedInRightCoset(W, x);
  if y <> x then
    F0 := ReflectionRepresentationMatrix(W, y * x^-1) * F0;
  fi;
  WF := RightCoset(W, y);
  SetFilterObj(WF, IsReflectionCoset);
  SetReducedRepresentative(WF, y);
  SetCosetRepresentativeMatrix(WF, Immutable(F0));
  SetReflectionGroup(WF, W);
  Setter(PrintNameAndArgs)(WF, ["ReflectionCoset", Concatenation([W], phi)]);
  return WF;
end);

###########################################################################
##
##  <#GAPDoc Label="ReflectionTypeCoset">
##  <ManSection >
##  <Meth Arg="WF" Name="ReflectionType" Label="for reflection cosets"/>
##  <Returns>a list of records</Returns>
##  <Description>
##  For a reflection coset <A>WF</A> the reflection type is a list with one
##  record for each orbit of <M>\phi</M> on the irreducible components of
##  the group <M>W</M>. Such a record has a component <C>orbit</C> which is
##  the list of type records of the components in the orbit (see <Ref
##  Subsect="ss:TypeRecords"/>) such that the indices of a component are
##  mapped by <M>\phi</M> to those of the next one, and a component
##  <C>twist</C> which is the permutation of the indices of the first
##  component induced by <M>\phi^k</M>, <M>k</M> the length of the orbit.
##  <P/>
##  The indices are normalized for components
##  of type <M>D_4</M>, such that the twist is <C>(1,2)</C> in type
##  <M>{}^2D_4</M> and <C>(1,2,4)</C> in type <M>{}^3D_4</M>.
##  <P/>
##  The names (see <Ref Oper="ReflectionName"/>) of twisted types start
##  with the order of the twist, an orbit of several components gives a
##  name in brackets.
##  <Example><![CDATA[
##  gap> W := CoxeterGroup("A", 2, "A", 2, "D", 4);;
##  gap> WF := ReflectionCoset(W, (1,3)(2,4)(5,6,8));
##  <reflection coset of type (A2xA2)x3D4>
##  gap> ReflectionType(WF);
##  [ rec( orbit := [ rec( indices := [ 1, 2 ], rank := 2, series := "A" ), 
##            rec( indices := [ 3, 4 ], rank := 2, series := "A" ) ], twist := () 
##       ), 
##    rec( orbit := [ rec( indices := [ 5 .. 8 ], rank := 4, series := "D" ) ], 
##        twist := (5,6,8) ) ]
##  gap> PrintDiagram(WF);
##  phi permutes the next 2 components
##  A2 1 - 2
##  A2 3 - 4
##  phi acts as (5,6,8) on the component below
##  D4 5
##      \
##       7 - 8
##      /
##     6
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
InstallMethod(ReflectionType, "for reflection cosets", [IsReflectionCoset],
function(WF)
  local W, type, phi, inc, c, phifus, cycles, res, cyc, comp, J, twist, o,
        i, t;
  W := ReflectionGroup(WF);
  type := ReflectionType(W);
  if type = fail then
    return fail;
  fi;
  phi := ReducedRepresentative(WF);
  inc := RootsInclusion(W);
  # phi on the roots of W
  phifus := PermList(List(inc, i-> Position(inc, i^phi)));
  c := List(type, a-> Set(a.indices));
  cycles := Cycles(PermList(List(c, a-> Position(c, OnSets(a, phifus)))),
                   [1..Length(type)]);
  res := [];
  for cyc in cycles do
    comp := List(type{cyc}, ShallowCopy);
    J := comp[1].indices;
    twist := RestrictedPerm(phifus^Length(comp), J);
    if comp[1].series = "D" and Length(J) = 4 then
      # adjustment such that in type ^2D_4 the permutation of J is (1,2),
      # and in type ^3D_4 the permutation of J is (1,2,4)
      o := Order(twist);
      if o = 2 then
        i := First([1, 2, 4], x-> J[x] = J[x]^twist);
        comp[1].indices := J{Concatenation(Difference([1, 2, 4], [i]),
                                           [3, i])};
      elif o = 3 and J[1]^twist <> J[2] then
        comp[1].indices := J{[1, 4, 3, 2]};
      fi;
    fi;
    for i in [2..Length(comp)] do
      comp[i].indices := OnTuples(comp[i-1].indices, phifus);
    od;
    Add(res, rec(orbit := comp, twist := twist));
  od;
  return res;
end);

##  the series of the twisted type (if twist is not trivial) for data
BindGlobal("CHEVIE_TwistedTypeKeys", function(t)
  local b, o;
  b := t.orbit[1];
  o := Order(t.twist);
  if o = 1 then
    return TypeKeys(b);
  elif b.series = "A" then
    return ["2A", b.rank];
  elif b.series = "D" and o = 2 then
    return ["2D", b.rank];
  elif b.series = "D" and o = 3 then
    return ["3D", 4];
  elif b.series = "E" then
    return ["2E", 6];
  elif b.series = "F" then
    return ["2F", 4];
  elif b.series = "B" and b.rank = 2 then
    return ["2I", 4];
  elif b.series = "G" then
    return ["2I", 6];
  elif b.series = "I" then
    return ["2I", b.bond];
  fi;
  Error("no data for this twisted type");
end);

##  names for coset types
InstallMethod(ReflectionName, "for coset type records", [IsRecord], 1,
function(t)
  local opt, res, o;
  if not IsBound(t.orbit) then
    TryNextMethod();
  fi;
  opt := CHEVIE_NameOptions();
  res := "";
  o := Order(t.twist);
  if o <> 1 then
    if opt.TeX then
      Append(res, "{}^");
    fi;
    Append(res, String(o));
    if opt.TeX then
      Append(res, "\\kern-0.2em ");
    fi;
  fi;
  if Length(t.orbit) = 1 then
    Append(res, ReflectionName(t.orbit[1]));
  else
    Append(res, Concatenation("(", ReflectionName(t.orbit), ")"));
  fi;
  return res;
end);

InstallMethod(ReflectionName, "for reflection cosets", [IsReflectionCoset],
function(WF)
  local type;
  type := ReflectionType(WF);
  if type = fail then
    return fail;
  fi;
  return ReflectionName(type);
end);

InstallMethod(ViewString, "for reflection cosets", [IsReflectionCoset], 
              SUM_FLAGS,
function(WF)
  local t;
  t := ReflectionType(WF);
  if t = fail then
    return "<reflection coset>";
  fi;
  return Concatenation("<reflection coset of type ", ReflectionName(t), ">");
end);
InstallMethod(ViewObj, "for reflection cosets", [IsReflectionCoset], 
              SUM_FLAGS,
function(WF)
  Print(ViewString(WF));
end);

InstallMethod(PrintDiagram, "for reflection cosets", [IsReflectionCoset],
function(WF)
  local lab, t, c;
  lab := GeneratingReflectionsInclusion(ReflectionGroup(WF));
  for t in ReflectionType(WF) do
    if Length(t.orbit) > 1 then
      Print("phi permutes the next ", Length(t.orbit), " components\n");
    fi;
    if t.twist <> () then
      Print("phi");
      if Length(t.orbit) > 1 then
        Print("^", Length(t.orbit));
      fi;
      Print(" acts as ", t.twist, " on the component below\n");
    fi;
    for c in t.orbit do
      CHEVIE_PrintDiagramComponent(c, lab);
    od;
  od;
end);

###########################################################################
##
##  <#GAPDoc Label="PhiFactors">
##  <ManSection >
##  <Attr Arg="WF" Name="ReflectionDegrees" Label="for reflection cosets"/>
##  <Attr Arg="WF" Name="PhiFactors" />
##  <Returns>lists of integers and roots of unity</Returns>
##  <Description>
##  For a finite reflection coset <A>WF</A> <M>= W\phi</M> with known type
##  there is a basis of homogeneous invariants of <M>W</M> which are
##  eigenvectors of <M>\phi</M>. <Ref Attr="ReflectionDegrees" Label="for
##  reflection cosets"/> returns the degrees of these invariants and
##  <Ref Attr="PhiFactors"/> the corresponding eigenvalues of
##  <M>\phi</M> (in the same order). The lists start with the entries for
##  the space of fixed points of <M>W</M> (degree 1).
##  <Example>
##  gap> WF := ReflectionCoset(CoxeterGroup("A", 3), (1,3));;
##  gap> ReflectionDegrees(WF); PhiFactors(WF);
##  [ 2, 3, 4 ]
##  [ 1, -1, 1 ]
##  gap> WF := ReflectionCoset(CoxeterGroup("A", 2, "A", 2), (1,3)(2,4));;
##  gap> ReflectionDegrees(WF); PhiFactors(WF);
##  [ 2, 3, 2, 3 ]
##  [ 1, 1, -1, -1 ]
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
BindGlobal("CHEVIE_FixedSpaceEigenvalues", function(WF)
  local W, ext, F, cp, x, res, n, k, f;
  W := ReflectionGroup(WF);
  if LieRank(W) = SemisimpleRank(W) then
    return [];
  fi;
  ext := BaseExtensionRoots(W);
  F := (ext[1] * CosetRepresentativeMatrix(WF)) * ext[2];
  # the eigenvalues of F, roots of unity
  n := Order(F);
  res := [];
  cp := CharacteristicPolynomial(F);
  x := IndeterminateOfUnivariateRationalFunction(cp);
  for k in [0..n-1] do
    f := Value(cp, E(n)^k);
    while f = 0 do
      Add(res, E(n)^k);
      cp := cp / (x - E(n)^k);
      f := Value(cp, E(n)^k);
    od;
  od;
  return res;
end);

InstallMethod(ReflectionDegrees, "for reflection cosets",
              [IsReflectionCoset],
function(WF)
  local res, t, d;
  res := ListWithIdenticalEntries(Length(CHEVIE_FixedSpaceEigenvalues(WF)),
                                  1);
  for t in ReflectionType(WF) do
    d := TypeData("ReflectionDegrees", t.orbit[1]);
    Append(res, Concatenation(ListWithIdenticalEntries(Length(t.orbit), d)));
  od;
  return res;
end);

InstallMethod(PhiFactors, "for reflection cosets", [IsReflectionCoset],
function(WF)
  local res, t, k, f, n, j, i;
  res := ShallowCopy(CHEVIE_FixedSpaceEigenvalues(WF));
  for t in ReflectionType(WF) do
    k := Length(t.orbit);
    if t.twist = () then
      f := ListWithIdenticalEntries(Length(TypeData("ReflectionDegrees",
                                                    t.orbit[1])), 1);
    else
      f := CallFuncList(CHEVIE.GetData, Concatenation(["PhiFactors"], 
                        CHEVIE_TwistedTypeKeys(t)));
    fi;
    # descent of scalars: all k-th roots of the eigenvalues (first all
    # first roots, then all second roots, ..., as in CHEVIE)
    f := List(f, function(r)
      n := Order(r);
      j := First([0..n-1], j-> E(n)^j = r);
      return E(n*k)^j;
    end);
    for i in [0..k-1] do
      Append(res, f * E(k)^i);
    od;
  od;
  return res;
end);

###########################################################################
##
##  <#GAPDoc Label="CosetClasses">
##  <ManSection >
##  <Heading>Classes and characters of reflection cosets</Heading>
##  <Meth Arg="WF" Name="ConjugacyClasses" Label="for reflection cosets"/>
##  <Meth Arg="WF" Name="CharacterTable" Label="for reflection cosets"/>
##  <Description>
##  Let <A>WF</A> <M>= W\phi</M> be a reflection coset, where <M>\phi</M> 
##  is <Ref Attr="ReducedRepresentative"/><C>(<A>WF</A>)</C>, and write 
##  <M>\phi(x) = \phi x \phi^{-1}</M> for <M>x \in W</M>. Two elements 
##  <M>v, w \in W</M> are called <E><M>\phi</M>-conjugate</E> if there is
##  an <M>x \in W</M> with <M>v = x w \phi(x)^{-1}</M>, the equivalence 
##  classes of this relation are the <E><M>\phi</M>-conjugacy classes</E> 
##  of <M>W</M>. Since <M>x (w\phi) x^{-1} = (x w \phi(x)^{-1}) \phi</M>,
##  for each <M>\phi</M>-conjugacy class <M>C</M> of <M>W</M> the set 
##  <M>C\phi</M> is a <M>W</M>-conjugacy class in the coset <A>WF</A>, and
##  all <M>W</M>-conjugacy classes in <A>WF</A> are of this form. The sets 
##  <M>C\phi</M> are also conjugacy classes of the group generated by 
##  <M>W</M> and <M>\phi</M>.
##  <P/>
##  For Coxeter cosets with known type the <M>\phi</M>-conjugacy classes
##  are described by the data of this package. 
##  <Ref Meth="ConjugacyClasses" Label="for reflection cosets"/> returns the
##  list of classes <M>C\phi</M> (as conjugacy classes of the group 
##  generated by <M>W</M> and <M>\phi</M>). The attributes <Ref 
##  Attr="WordsClassRepresentatives"/> (words for representatives of the 
##  <M>\phi</M>-conjugacy classes <M>C</M> of <M>W</M>, so the 
##  corresponding element times <M>\phi</M> is a representative of 
##  <M>C\phi</M>),
##  <Ref Attr="ClassParameters" Label="for reflection groups"/> and
##  <Ref Attr="ClassNames" Label="for reflection groups"/> (also with the
##  option <C>TeX</C>) are available as for reflection groups. 
##  <P/>
##  The characters of the coset are the extensions of the
##  <M>\phi</M>-stable irreducible characters of <M>W</M> to the group
##  generated by <M>W</M> and <M>\phi</M>, restricted to the coset; the 
##  <E>preferred extensions</E> of Lusztig are used, see <Cite Key="Lus86" 
##  Where="17.2"/>. The
##  attributes <Ref Attr="CharacterParameters" Label="for reflection
##  groups"/> and <Ref Attr="CharacterNames" Label="for reflection groups"/>
##  (also with the option <C>TeX</C>) describe these characters, and
##  <Ref Meth="CharacterTable" Label="for reflection cosets"/> returns a
##  character table object containing the values of these characters on
##  the classes of the coset (this is not a character table of a group).
##  <Example><![CDATA[
##  gap> WF := ReflectionCoset(CoxeterGroup("A", 3), (1,3));;
##  gap> ClassNames(WF);
##  [ "1111", "211", "22", "31", "4" ]
##  gap> WordsClassRepresentatives(WF);
##  [ [ 1, 2, 1, 3, 2, 1 ], [ 2 ], [  ], [ 2, 3 ], [ 3 ] ]
##  gap> List(ConjugacyClasses(WF), Size);
##  [ 1, 6, 3, 8, 6 ]
##  gap> Display(CharacterTable(WF));
##  W(2A3)
##  
##        2  3  2  3  .  2
##        3  1  .  .  1  .
##  
##          2a 2b 2c 6a 4a
##  
##  1111     1 -1  1  1 -1
##  211     -3  1  1  . -1
##  22       2  .  2 -1  .
##  31      -3 -1  1  .  1
##  4        1  1  1  1  1
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
BindGlobal("CHEVIE_CosetTypeData", function(WF, func)
  local type, res, t, d;
  type := ReflectionType(WF);
  if type = fail then
    return fail;
  fi;
  res := [];
  for t in type do
    d := CallFuncList(CHEVIE.GetData, Concatenation([func],
                      CHEVIE_TwistedTypeKeys(t)));
    if d = fail then
      return fail;
    fi;
    Add(res, d);
  od;
  return res;
end);

DeclareAttribute("CHEVIE_ClassInfos", IsReflectionCoset);
InstallMethod(CHEVIE_ClassInfos, [IsReflectionCoset],
function(WF)
  local ci, type, i, k, s;
  ci := CHEVIE_CosetTypeData(WF, "ClassInfo");
  if ci = fail then
    return fail;
  fi;
  type := ReflectionType(WF);
  for i in [1..Length(ci)] do
    k := Length(type[i].orbit);
    if k > 1 then
      ci[i] := ShallowCopy(ci[i]);
      s := Product(TypeData("ReflectionDegrees", type[i].orbit[1]));
      ci[i].classes := ci[i].classes * s^(k-1);
    fi;
  od;
  return ci;
end);
DeclareAttribute("CHEVIE_CharInfos", IsReflectionCoset);
InstallMethod(CHEVIE_CharInfos, [IsReflectionCoset],
              WF-> CHEVIE_CosetTypeData(WF, "CharInfo"));

InstallMethod(WordsClassRepresentatives, "for reflection cosets",
              [IsReflectionCoset],
function(WF)
  local ci, type;
  ci := CHEVIE_ClassInfos(WF);
  if ci = fail then
    TryNextMethod();
  fi;
  type := ReflectionType(WF);
  return CHEVIE_CombineComponents([1..Length(ci)],
           i-> List(ci[i].classtext, w-> type[i].orbit[1].indices{w}),
           Concatenation);
end);

InstallMethod(ClassParameters, "for reflection cosets", [IsReflectionCoset],
function(WF)
  local ci;
  ci := CHEVIE_ClassInfos(WF);
  if ci = fail then
    TryNextMethod();
  fi;
  return CHEVIE_CombineComponents(ci, c-> c.classparams, IdFunc);
end);

InstallMethod(CHEVIE_TeXClassNames, "for reflection cosets", [IsReflectionCoset],
function(WF)
  local ci;
  ci := CHEVIE_ClassInfos(WF);
  if ci = fail then
    TryNextMethod();
  fi;
  return CHEVIE_CombineComponents(ci, c-> c.classnames,
           l-> JoinStringsWithSeparator(l, ","));
end);

InstallMethod(ClassNames, "for reflection cosets", [IsReflectionCoset],
function(WF)
  local ci;
  ci := CHEVIE_ClassInfos(WF);
  if ci = fail then
    TryNextMethod();
  fi;
  return CHEVIE_CombineComponents(ci, c-> List(c.classnames, TeXStrip),
           l-> JoinStringsWithSeparator(l, ","));
end);

InstallMethod(ConjugacyClasses, "for reflection cosets", [IsReflectionCoset],
function(WF)
  local W, phi, Wt, ci, sizes, res, cl, w, i;
  ci := CHEVIE_ClassInfos(WF);
  if ci = fail then
    TryNextMethod();
  fi;
  W := ReflectionGroup(WF);
  phi := ReducedRepresentative(WF);
  Wt := ClosureGroup(W, phi);
  sizes := CHEVIE_CombineComponents(ci, c-> c.classes, Product);
  res := [];
  for i in [1..Length(sizes)] do
    w := WordsClassRepresentatives(WF)[i];
    cl := ConjugacyClass(Wt, ElementWordGeneratingReflections(W, w) * phi);
    SetSize(cl, sizes[i]);
    SetCHEVIE_ClassName(cl, ClassNames(WF)[i]);
    Add(res, cl);
  od;
  return res;
end);

InstallMethod(CharacterParameters, "for reflection cosets",
              [IsReflectionCoset],
function(WF)
  local ci;
  ci := CHEVIE_CharInfos(WF);
  if ci = fail then
    TryNextMethod();
  fi;
  return CHEVIE_CombineComponents(ci, c-> c.charparams, IdFunc);
end);

InstallMethod(CHEVIE_TeXCharacterNames, "for reflection cosets",
              [IsReflectionCoset],
function(WF)
  local ci;
  ci := CHEVIE_CharInfos(WF);
  if ci = fail then
    TryNextMethod();
  fi;
  return CHEVIE_CombineComponents(ci, c-> c.charnames,
           l-> JoinStringsWithSeparator(l, ","));
end);

InstallMethod(CharacterNames, "for reflection cosets", [IsReflectionCoset],
function(WF)
  local ci;
  ci := CHEVIE_CharInfos(WF);
  if ci = fail then
    TryNextMethod();
  fi;
  return CHEVIE_CombineComponents(ci, c-> List(c.charnames, TeXStrip),
           l-> JoinStringsWithSeparator(l, ","));
end);

InstallOtherMethod(CharacterTable, "for reflection cosets",
                   [IsReflectionCoset],
function(WF)
  local irrs, irr, a, ci, sizes, W, tbl;
  irrs := CHEVIE_CosetTypeData(WF, "CharTable");
  if irrs = fail then
    Error("CharacterTable: no data for this reflection coset");
  fi;
  irr := [[1]];
  for a in irrs do
    irr := KroneckerProduct(irr, a);
  od;
  ci := CHEVIE_ClassInfos(WF);
  sizes := CHEVIE_CombineComponents(ci, c-> c.classes, Product);
  W := ReflectionGroup(WF);
  tbl := rec(
    UnderlyingCharacteristic := 0,
    Size := Size(W),
    SizesConjugacyClasses := sizes,
    SizesCentralizers := List(sizes, x-> Size(W)/x),
    OrdersClassRepresentatives := List(ConjugacyClasses(WF),
                                       c-> Order(Representative(c))),
    Identifier := Concatenation("W(", ReflectionName(WF), ")"),
    ClassParameters := ClassParameters(WF),
    CharacterParameters := CharacterParameters(WF),
    CharacterNames := CharacterNames(WF),
    InfoText := "values of the characters of a reflection coset"
  );
  ConvertToCharacterTableNC(tbl);
  SetIrr(tbl, List(irr, x-> ClassFunction(tbl, x)));
  return tbl;
end);
