############################################################################
##  
#W  NatRep.gi             GAP package ReflectionGroups          Frank Lübeck
##  
##  The files NatRep.g{d,i} contain methods for the symmetric groups and the
##  Weyl groups of type B and D in their natural permutation 
##  representations.
##  

###########################################################################
##  
##  <#GAPDoc Label="IsNaturalSymmetricReflectionGroup">
##  <ManSection >
##  <Filt Arg="W" Name="IsNaturalSymmetricReflectionGroup" />
##  <Description>
##  This filter is implied by <Ref Prop="IsNaturalSymmetricGroup" 
##  BookName="Reference"/> and it is set for reflection subgroups of groups 
##  in this filter (these are direct products of symmetric groups on the 
##  orbits of the subgroup). Such a group is in <Ref 
##  Filt="CanIsLeftDescending"/> (and so in <Ref 
##  Filt="CanCoxeterGenerators"/>), its Coxeter generators are the 
##  transpositions of consecutive moved points in each orbit (with the 
##  orbits ordered by their smallest points). The Coxeter length of an 
##  element is its number of inversions.
##  <P/>
##  For the natural symmetric groups of &GAP; (see <Ref 
##  Prop="IsNaturalSymmetricGroup" BookName="Reference"/>) the methods of
##  &GAP; are used for <C>ConjugacyClasses</C> and <C>CharacterTable</C>, 
##  to stay compatible with &GAP;. So, for these groups the ordering of 
##  classes and characters may be different from the ordering described in
##  <Ref Attr="WordsClassRepresentatives"/> and <Ref 
##  Attr="CharacterParameters" Label="for reflection groups"/>. The 
##  functions of this package still use the ordering of the data internally.
##  <Example><![CDATA[
##  gap> W := SymmetricGroup(4);;
##  gap> CanCoxeterGenerators(W);
##  true
##  gap> CoxeterGenerators(W);
##  [ (1,2), (2,3), (3,4) ]
##  gap> ReflectionName(W);
##  "A3"
##  gap> CoxeterWord(W, (1,4,2));
##  <1232>
##  gap> CoxeterLength(W, LongestCoxeterElement(W));
##  6
##  gap> U := ReflectionSubgroupByElements(W, [(1,3), (2,4)]);;
##  gap> IsNaturalSymmetricReflectionGroup(U); CoxeterGenerators(U);
##  true
##  [ (1,3), (2,4) ]
##  gap> CoxeterGenerators(SymmetricGroup([2, 5, 7]));
##  [ (2,5), (5,7) ]
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
# the moved points, concatenation of the sorted orbits, and the positions
# k in this list such that the k-th and (k+1)-th points form a Coxeter 
# generator
InstallMethod(CHEVIE_OrbitsMovedPoints, [IsNaturalSymmetricReflectionGroup],
function(W)
  local orbs, i, ind, a;
  orbs := Set(List(Orbits(W, MovedPoints(W)), Set));
  i := 0;
  ind := [];
  for a in orbs do
    Append(ind, [i+1..i+Length(a)-1]);
    i := i+Length(a);
  od;
  return [Concatenation(orbs), ind];
end);

InstallMethod(CoxeterGenerators, [IsNaturalSymmetricReflectionGroup],
function(W)
  local pts;
  pts := CHEVIE_OrbitsMovedPoints(W);
  return List(pts[2], k-> (pts[1][k], pts[1][k+1]));
end);

# s x is shorter than x if and only if the points of s are in reversed 
# order after applying x
InstallMethod(IsLeftDescending, 
        [IsNaturalSymmetricReflectionGroup, IsPerm, IsInt],
function(W, x, i)
  local pts, k;
  pts := CHEVIE_OrbitsMovedPoints(W);
  k := pts[2][i];
  return pts[1][k]^x > pts[1][k+1]^x;
end);

InstallMethod(FirstLeftDescending, 
        [IsNaturalSymmetricReflectionGroup, IsPerm],
function(W, x)
  local pts, p, i;
  pts := CHEVIE_OrbitsMovedPoints(W);
  p := OnTuples(pts[1], x);
  for i in [1..Length(pts[2])] do
    if p[pts[2][i]] > p[pts[2][i]+1] then
      return i;
    fi;
  od;
  return fail;
end);

InstallMethod(LeftDescentSet, 
        [IsNaturalSymmetricReflectionGroup, IsPerm],
function(W, x)
  local pts, p;
  pts := CHEVIE_OrbitsMovedPoints(W);
  p := OnTuples(pts[1], x);
  return Filtered([1..Length(pts[2])], i-> p[pts[2][i]] > p[pts[2][i]+1]);
end);

# the length is the number of inversions in each orbit
InstallMethod(CoxeterLength, [IsNaturalSymmetricReflectionGroup, IsPerm],
function(W, x)
  local pts, res, orb, p, i, j;
  pts := CHEVIE_OrbitsMovedPoints(W);
  res := 0;
  for orb in Orbits(W, pts[1]) do
    p := OnTuples(Set(orb), x);
    for i in [1..Length(p)] do
      for j in [i+1..Length(p)] do
        if p[i] > p[j] then
          res := res + 1;
        fi;
      od;
    od;
  od;
  return res;
end);

# reflection subgroups are again of this kind
InstallMethod(ReflectionSubgroup, 
        [IsNaturalSymmetricReflectionGroup, IsList], 10,
function(W, l)
  local res;
  if ForAll(l, i-> i <= NrGeneratingReflections(W)) then
    # parabolic case, avoid listing all reflections
    res := Subgroup(W, GeneratingReflections(W){l});
  else
    res := Subgroup(W, Reflections(W){l});
  fi;
  SetFilterObj(res, IsNaturalSymmetricReflectionGroup);
  SetReflectionParent(res, W);
  return res;
end);

###########################################################################
##  
##  <#GAPDoc Label="NaturalWeylB">
##  <ManSection >
##  <Func Arg="l" Name="NaturalWeylB" />
##  <Func Arg="l" Name="NaturalWeylD" />
##  <Filt Arg="W" Name="IsNaturalWeylBReflectionGroup" />
##  <Filt Arg="W" Name="IsNaturalWeylDReflectionGroup" />
##  <Returns>a permutation group</Returns>
##  <Description>
##  These functions return the Weyl groups of type <M>B_l</M> and 
##  <M>D_l</M> as groups of signed permutations, that is as permutation 
##  groups on <M>[1..2l]</M> commuting with the permutation which maps 
##  <M>i</M> to <M>2l+1-i</M> (think of <M>2l+1-i</M> as <M>-i</M>). The 
##  groups are in the filters <Ref Filt="IsNaturalWeylBReflectionGroup"/> 
##  and <Ref Filt="IsNaturalWeylDReflectionGroup"/>, respectively, which 
##  imply <Ref Filt="CanIsLeftDescending"/>. 
##  <P/>
##  The Coxeter generators are <M>s_i = (i,i+1)(2l-i,2l+1-i)</M> for 
##  <M>1 \leq i &lt; l</M>, and <M>s_l = (l,l+1)</M> for type <M>B_l</M>
##  and <M>s_l = (l-1,l+1)(l,l+2)</M> for type <M>D_l</M>. Note that this
##  numbering of the generators is different from the standard numbering
##  of type <M>B_l</M> and <M>D_l</M> (see <Ref Oper="PrintDiagram"/>).
##  <Example><![CDATA[
##  gap> W := NaturalWeylB(3);;
##  gap> CoxeterGenerators(W);
##  [ (1,2)(5,6), (2,3)(4,5), (3,4) ]
##  gap> ReflectionName(W); Size(W);
##  "B3"
##  48
##  gap> CoxeterLength(W, LongestCoxeterElement(W));
##  9
##  gap> W := NaturalWeylD(4);;
##  gap> CoxeterGenerators(W);
##  [ (1,2)(7,8), (2,3)(6,7), (3,4)(5,6), (3,5)(4,6) ]
##  gap> ReflectionName(W); Size(W);
##  "D4"
##  192
##  gap> CoxeterWord(W, LongestCoxeterElement(W));
##  <121321421324>
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
InstallGlobalFunction(NaturalWeylB, function(l)
  local gens, res;
  gens := List([1..l-1], i-> (i,i+1)(2*l-i,2*l+1-i));
  Add(gens, (l,l+1));
  res := GroupWithGenerators(gens);
  SetFilterObj(res, IsNaturalWeylBReflectionGroup);
  SetCoxeterGenerators(res, gens);
  Setter(PrintNameAndArgs)(res, ["NaturalWeylB", [l]]);
  return res;
end);

InstallMethod(IsLeftDescending, 
        [IsNaturalWeylBReflectionGroup, IsPerm, IsInt],
function(W, x, i)
  return i^x > (i+1)^x;
end);

InstallGlobalFunction(NaturalWeylD, function(l)
  local gens, res;
  if l < 2 then
    Error("NaturalWeylD: the rank must be at least 2");
  fi;
  gens := List([1..l-1], i-> (i,i+1)(2*l-i,2*l+1-i));
  Add(gens, (l-1,l)(l+1,l+2)^(l,l+1));
  res := GroupWithGenerators(gens);
  SetFilterObj(res, IsNaturalWeylDReflectionGroup);
  SetCoxeterGenerators(res, gens);
  Setter(PrintNameAndArgs)(res, ["NaturalWeylD", [l]]);
  return res;
end);

# s_l is conjugate to s_(l-1) under t = (l,l+1) (an automorphism of W(D_l)
# preserving the length), so s_l x < x if and only if s_(l-1) x^t < x^t
InstallMethod(IsLeftDescending, 
        [IsNaturalWeylDReflectionGroup, IsPerm, IsInt],
function(W, x, i)
  local l;
  l := Length(CoxeterGenerators(W));
  if i = l then
    x := x^(l,l+1);
    i := l-1;
  fi;
  return i^x > (i+1)^x;
end);
