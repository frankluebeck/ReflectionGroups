############################################################################
##  
#W  ComplexRefl.gi        GAP package ReflectionGroups          Frank Lübeck
##  
##  The files ComplexRefl.g{d,i} contain the construction of the 
##  irreducible finite complex reflection groups.
##  

###########################################################################
##  
##  <#GAPDoc Label="ComplexReflectionGroup">
##  <ManSection >
##  <Func Arg="n" Name="ComplexReflectionGroup" 
##        Label="for a Shephard-Todd number"/>
##  <Func Arg="p, q, r" Name="ComplexReflectionGroup" 
##        Label="for an imprimitive group"/>
##  <Returns>a finite reflection group</Returns>
##  <Description>
##  The irreducible finite complex reflection groups are classified by 
##  Shephard and Todd, they consist of the infinite family of groups 
##  <M>G(p,q,r)</M> (for positive integers <M>p,q,r</M> with <M>q</M> 
##  dividing <M>p</M>, where <M>r = 1</M> implies <M>q = 1</M>), and 34 
##  exceptional groups <M>G_4, \ldots, G_{37}</M>. 
##  <P/>
##  This function returns the group with Shephard-Todd number <A>n</A> (an
##  integer in <M>[4..37]</M>), or the group <M>G(p,q,r)</M>, respectively,
##  as permutation group on its roots, see <Ref Func="PermRootGroup" 
##  Label="for roots and coroots"/>. 
##  <P/>
##  If the group is a Coxeter group (this is the case for <M>G(1,1,r) = 
##  A_{r-1}</M>, <M>G(2,1,r) = B_r</M>, <M>G(2,2,r) = D_r</M>, <M>G(p,p,2)
##  = I_2(p)</M>, and <M>G_{23} = H_3</M>, <M>G_{28} = F_4</M>, 
##  <M>G_{30} = H_4</M>, <M>G_{35}, G_{36}, G_{37} = E_6, E_7, E_8</M>)
##  then the result of <Ref Func="CoxeterGroup" Label="for series and rank"/>
##  for the corresponding type is returned. Note that in the degenerate 
##  cases the recognized type is used: <M>G(2,2,2)</M>, <M>G(2,2,3)</M>,
##  <M>G(3,3,2)</M>, <M>G(4,4,2)</M> and <M>G(6,6,2)</M> are of type 
##  <M>A_1 \times A_1</M>, <M>A_3</M>, <M>A_2</M>, <M>B_2</M> and 
##  <M>G_2</M>, respectively.
##  <P/>
##  The reflection type of the result has the series <C>"ST"</C> and the 
##  component <C>ST</C> with the Shephard-Todd number or the components 
##  <C>p</C>, <C>q</C> (and <C>rank</C> equal to <A>r</A>).
##  <Example><![CDATA[
##  gap> W := ComplexReflectionGroup(4);
##  <reflection group of type G4>
##  gap> Size(W); ReflectionDegrees(W); ReflectionCoDegrees(W);
##  24
##  [ 4, 6 ]
##  [ 0, 2 ]
##  gap> PrintDiagram(W);
##  G4 1(3)--2(3)
##  gap> W := ComplexReflectionGroup(3, 3, 3);
##  <reflection group of type G333>
##  gap> PrintDiagram(W);
##  G333 1
##       |\
##       |=3
##       |/
##       2
##  gap> ComplexReflectionGroup(28);
##  <Coxeter group of type F4>
##  gap> W := ComplexReflectionGroup(6, 2, 3);;
##  gap> Size(W); NrGeneratingReflections(W); ReflectionType(W);
##  648
##  4
##  [ rec( indices := [ 1 .. 4 ], p := 6, q := 2, rank := 3, series := "ST" ) ]
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
InstallGlobalFunction(ComplexReflectionGroup, function(arg...)
  local t, p, q, r, n, rts, crts, ev, W;
  if Length(arg) = 3 then
    p := arg[1];
    q := arg[2];
    r := arg[3];
    if not (ForAll(arg, IsPosInt) and p mod q = 0 and (r > 1 or q = 1)) then
      Error("ComplexReflectionGroup: (p,q,r) must satisfy: p, q, r > 0, ",
            "q | p, and r = 1 implies q = 1");
    fi;
    if p = 2 and q = 1 then
      if r = 1 then 
        return CoxeterGroup("A", 1);
      else 
        return CoxeterGroup("B", r);
      fi;
    elif p = 2 and q = 2 then 
      return CoxeterGroup("D", r);
    elif p = 1 then 
      if r = 1 then 
        return CoxeterGroup();
      else 
        return CoxeterGroup("A", r-1);
      fi;
    elif r = 2 and p = q then 
      return CoxeterGroup("I", 2, p);
    fi;
    t := rec(series := "ST", p := p, q := q, rank := r);
  elif Length(arg) = 1 and IsInt(arg[1]) and arg[1] in [4..37] then
    n := arg[1];
    if n in [23, 28, 30, 35, 36, 37] then
      return CallFuncList(CoxeterGroup, [["H",3], ["F",4], ["H",4], 
                ["E",6], ["E",7], ["E",8]][Position([23,28,30,35,36,37], n)]);
    fi;
    t := rec(series := "ST", ST := n, rank := 0);
  else
    Error("ComplexReflectionGroup: arguments must be p, q, r or an ",
          "integer in [4..37]");
  fi;
  rts := TypeData("GeneratingRoots", t);
  crts := TypeData("GeneratingCoroots", t);
  if crts <> fail then
    W := PermRootGroup(rts, crts);
  else
    ev := TypeData("EigenvaluesGeneratingReflections", t);
    W := PermRootGroup(rts, ev);
  fi;
  t.rank := Length(rts[1]);
  t.indices := [1..Length(rts)];
  SetReflectionType(W, [Immutable(t)]);
  W!.PrintNameAndArgs := ["ComplexReflectionGroup", arg];
  return W;
end);

###########################################################################
##  
##  <#GAPDoc Label="ReflectionCoDegrees">
##  <ManSection >
##  <Attr Arg="W" Name="ReflectionCoDegrees" />
##  <Attr Arg="W" Name="BraidRelations" />
##  <Returns>a list of integers, a list of pairs of words</Returns>
##  <Description>
##  For a finite reflection group <A>W</A> with known reflection type 
##  <Ref Attr="ReflectionCoDegrees"/> returns the list of codegrees 
##  of <A>W</A>. For Coxeter groups these are the degrees minus 2. If 
##  <A>W</A> has generating roots this list starts with a <C>-1</C> for 
##  each dimension of the space of fixed points of <A>W</A>. As for 
##  <Ref Attr="ReflectionDegrees"/> the list is not sorted.
##  <P/>
##  <Ref Attr="BraidRelations"/> returns a list of relations 
##  <C>[w1, w2]</C> (meaning that the words <C>w1</C> and <C>w2</C> in the 
##  generating reflections describe the same element) which together with 
##  the orders of the generating reflections give a presentation of 
##  <A>W</A>. Removing the relations for the orders gives a presentation 
##  of the corresponding braid group.
##  <Example>
##  gap> W := ComplexReflectionGroup(31);;
##  gap> ReflectionDegrees(W); ReflectionCoDegrees(W);
##  [ 8, 12, 20, 24 ]
##  [ 0, 12, 16, 28 ]
##  gap> BraidRelations(ComplexReflectionGroup(4));
##  [ [ [ 1, 2, 1 ], [ 2, 1, 2 ] ] ]
##  gap> BraidRelations(CoxeterGroup("B", 2));
##  [ [ [ 2, 1, 2, 1 ], [ 1, 2, 1, 2 ] ] ]
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
BindGlobal("CHEVIE_FiniteType", function(W)
  local type;
  type := ReflectionType(W);
  if type = fail or 
     ForAny(type, t-> IsBound(t.affine) and t.affine = true) then
    Error("group must be finite with known type");
  fi;
  return type;
end);

InstallMethod(ReflectionCoDegrees, "via reflection type", 
              [CanGeneratingReflections],
function(W)
  local res, t;
  res := [];
  if CanGeneratingRoots(W) then
    res := ListWithIdenticalEntries(LieRank(W) - SemisimpleRank(W), -1);
  fi;
  for t in CHEVIE_FiniteType(W) do
    if t.series = "ST" then
      Append(res, TypeData("ReflectionCoDegrees", t));
    else
      Append(res, TypeData("ReflectionDegrees", t) - 2);
    fi;
  od;
  return res;
end);

InstallMethod(BraidRelations, "via reflection type", 
              [CanGeneratingReflections],
function(W)
  local res, t, m, rel, i, j, w;
  res := [];
  for t in CHEVIE_FiniteType(W) do
    if t.series = "ST" then
      rel := TypeData("BraidRelations", t);
    else
      # from the Coxeter matrix
      m := CoxeterMatrixCartanMatrix(CartanMatrix(t));
      w := function(i, j, b)
        return List([1..b], k-> i*(k mod 2) + j*((1-k) mod 2));
      end;
      rel := [];
      for i in [1..Length(m)] do
        for j in [1..i-1] do
          Add(rel, [w(i, j, m[i][j]), w(j, i, m[i][j])]);
        od;
      od;
    fi;
    Append(res, List(rel, x-> List(x, y-> t.indices{y})));
  od;
  return res;
end);

##  viewing reflection groups with known type
InstallMethod(ViewString, "for reflection groups with known type", 
              [CanGeneratingReflections and HasReflectionType], SUM_FLAGS+1,
function(W)
  local t;
  t := ReflectionType(W);
  if t = fail then
    TryNextMethod();
  fi;
  return Concatenation("<reflection group of type ", ReflectionName(t), ">");
end);
