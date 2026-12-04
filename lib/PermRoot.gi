############################################################################
##
#W  PermRoot.gi           GAP package ReflectionGroups          Frank Lübeck
##
##  The files PermRoot.g{d,i} contain functions for finite reflection
##  groups which are represented as permutation groups on their roots, in
##  particular for finite Coxeter groups with a root system.
##

###########################################################################
##
##  <#GAPDoc Label="IsFiniteCoxeterMatrix">
##  <ManSection >
##  <Func Arg="coxmat" Name="IsFiniteCoxeterMatrix" />
##  <Returns><K>true</K> or <K>false</K></Returns>
##  <Description>
##  The argument <A>coxmat</A> must be a Coxeter matrix, see <Ref
##  Func="IsCoxeterMatrix"/>. This function returns <K>true</K> if the
##  corresponding Coxeter group is finite and <K>false</K> otherwise. <P/>
##
##  This is decided by checking if the bilinear form with Gram matrix
##  <M>(-\cos(\pi/m_{ij}))_{i,j}</M> (where <M>m_{ij} = 0</M> stands for
##  <M>\infty</M> and yields the entry <M>-1</M>) is positive definite, see
##  <Cite Key="Hum90" Where="6.4"/>.
##  <Example>
##  gap> IsFiniteCoxeterMatrix([[1,3,2],[3,1,5],[2,5,1]]);  # H3
##  true
##  gap> IsFiniteCoxeterMatrix([[1,3,3],[3,1,3],[3,3,1]]);  # affine A2
##  false
##  gap> IsFiniteCoxeterMatrix([[1,0],[0,1]]);  # infinite dihedral
##  false
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
InstallGlobalFunction(IsFiniteCoxeterMatrix, function(coxmat)
  local n, b, m, i, j, k, d;
  n := Length(coxmat);
  b := List([1..n], i-> List([1..n], j-> 0));
  for i in [1..n] do
    for j in [1..n] do
      m := coxmat[i][j];
      if m = 0 then
        b[i][j] := -1;
      else
        b[i][j] := -(E(2*m) + E(2*m)^-1)/2;
      fi;
    od;
  od;
  # Sylvester's criterion with leading principal minors
  for k in [1..n] do
    d := DeterminantMat(b{[1..k]}{[1..k]});
    if d = 0 or not HasPositiveRealPartCyc(d) then
      return false;
    fi;
  od;
  return true;
end);

###########################################################################
##
##  <#GAPDoc Label="RootsCartanMatrix">
##  <ManSection >
##  <Func Arg="C" Name="RootsCartanMatrix" />
##  <Returns>a list of vectors</Returns>
##  <Description>
##  The argument <A>C</A> must be a Cartan matrix of a finite Coxeter group
##  (with <C>C[i][j]</C> the <C>i</C>-th coroot evaluated at the
##  <C>j</C>-th root). This function returns the list of positive roots of
##  the corresponding root system as coefficient vectors with respect to the
##  simple roots. The list starts with the simple roots. <P/>
##
##  The ordering is as follows: If <A>C</A> has integer entries the roots are
##  sorted by increasing height (the <E>height</E> of a root is the sum of 
##  the entries of its coefficient vector with respect to the simple roots,
##  so the simple roots are the roots of height 1), and roots of the same 
##  height by decreasing
##  lexicographic order of their coefficient vectors. Otherwise, the roots
##  are found by applying the simple reflections to the roots found so far.
##  <Example>
##  gap> RootsCartanMatrix([[2,-1],[-3,2]]);
##  [ [ 1, 0 ], [ 0, 1 ], [ 1, 1 ], [ 1, 2 ], [ 1, 3 ], [ 2, 3 ] ]
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
###########################################################################
##
##  <#GAPDoc Label="CoxeterComponentsCartanMatrix">
##  <ManSection >
##  <Func Arg="C" Name="CoxeterComponentsCartanMatrix" />
##  <Returns>a list of sets of positive integers</Returns>
##  <Description>
##  For a square matrix <A>C</A> (usually a Cartan matrix) this function
##  returns the connected components of the graph with vertices 
##  <M>1, \ldots, n</M> and an edge between <M>i</M> and <M>j</M> if
##  <A>C</A><M>[i][j] \neq 0</M> or <A>C</A><M>[j][i] \neq 0</M>. For a 
##  Cartan matrix these are the index sets of the irreducible components
##  of the corresponding reflection group, ordered by their smallest 
##  element.
##  <Example>
##  gap> C := [ [  2,  0, -1,  0 ],
##  >           [  0,  2,  0, -2 ],
##  >           [ -1,  0,  2,  0 ],
##  >           [  0, -1,  0,  2 ] ];;  # type A2 x B2
##  gap> CoxeterComponentsCartanMatrix(C);
##  [ [ 1, 3 ], [ 2, 4 ] ]
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
BindGlobal("CoxeterComponentsCartanMatrix", function(C)
  local n, comp, todo, c, i, j;
  n := Length(C);
  comp := [];
  todo := [1..n];
  while Length(todo) > 0 do
    c := [todo[1]];
    for i in c do
      for j in [1..n] do
        if (C[i][j] <> 0 or C[j][i] <> 0) and not j in c then
          Add(c, j);
        fi;
      od;
    od;
    c := Set(c);
    Add(comp, c);
    todo := Difference(todo, c);
  od;
  return comp;
end);

InstallGlobalFunction(RootsCartanMatrix, function(C)
  local irred, n, R, keys, a, v, c, x, k, i;
  # roots for irreducible integral Cartan matrix, in basis of simple roots,
  # as in CHEVIE's 'RootsCartan'
  irred := function(C)
    local l, I, R, old, new, r, j, p;
    l := Length(C);
    I := IdentityMat(l);
    R := [];
    old := I;
    while Length(old) > 0 do
      Add(R, old);
      new := [];
      for r in old do
        for j in [1..l] do
          p := C[j]*r;
          if p < 0 or (Length(R)-p-1 > 0 and r[j] > p and
                       r-(p+1)*I[j] in R[Length(R)-p-1]) then
            if not r+I[j] in new then
              Add(new, r+I[j]);
            fi;
          fi;
        od;
      od;
      old := new;
    od;
    # R[i] holds the positive roots of height i
    return Concatenation(R);
  end;

  n := Length(C);
  if n = 0 then
    return [];
  fi;
  if ForAll(C, r-> ForAll(r, IsInt)) then
    R := [];
    for c in CoxeterComponentsCartanMatrix(C) do
      for x in irred(C{c}{c}) do
        v := 0*[1..n];
        v{c} := x;
        Add(R, v);
      od;
    od;
    keys := List(R, x-> [Sum(x), -x]);
    SortParallel(keys, R);
  else
    R := IdentityMat(n);
    k := 1;
    while k <= Length(R) do
      a := R[k];
      for i in [1..n] do
        if a <> R[i] then
          v := a - R[i]*(a*C[i]);
          if not v in R then
            Add(R, v);
          fi;
        fi;
      od;
      k := k+1;
    od;
  fi;
  return R;
end);

##  generic: positions of generating roots in list of roots
InstallMethod(GeneratingRootsInclusion, ["CanGeneratingRoots"],
G-> [1..NrGeneratingRoots(G)]  );

###########################################################################
##
##  <#GAPDoc Label="CoxeterGroupPermutingRoots">
##  <ManSection >
##  <Func Arg="rts, crts" Name="CoxeterGroupPermutingRoots" />
##  <Returns>a permutation group</Returns>
##  <Attr Name="NrPositiveRoots" Arg="W" />
##  <Attr Name="CorootsBySimples" Arg="W" />
##  <Description>
##  The arguments <A>rts</A> and <A>crts</A> must be lists of 
##  roots and coroots, such that
##  <C><A>crts</A> * TransposedMat(<A>rts</A>)</C> is the Cartan matrix of
##  a finite Coxeter group.
##  This function returns the Coxeter group as a permutation group on its
##  roots, with the generating roots as simple roots. This group is in
##  the filter <Ref Filt="IsPermutingRoots"/>. <P/>
##
##  The list <C>Roots(W)</C> contains first the <C>N := NrPositiveRoots(W)</C>
##  positive roots, starting with the simple roots and ordered as
##  described in <Ref Func="RootsCartanMatrix"/>, and then the negative
##  roots in the same order, that is <C>Roots(W)[N+i] = -Roots(W)[i]</C>.
##  The elements of <C>W</C> are the permutations of the positions in
##  <C>Roots(W)</C> induced by the corresponding matrices (acting from the
##  right on row vectors). <P/>
##
##  <Ref Attr="CorootsBySimples"/> returns the coroots of <A>W</A> in the
##  basis of the generating coroots.
##  <P/>
##
##  Usually, such a group is constructed with 
##  <Ref Func="CoxeterGroup" Label="for a Cartan matrix"/>.
##  <Example><![CDATA[
##  gap> W := CoxeterGroupPermutingRoots([[1,-1,0],[0,1,-1]],
##  >                                    [[1,-1,0],[0,1,-1]]);
##  <Coxeter group of type A2>
##  gap> NrPositiveRoots(W);
##  3
##  gap> Roots(W);
##  [ [ 1, -1, 0 ], [ 0, 1, -1 ], [ 1, 0, -1 ], [ -1, 1, 0 ], [ 0, -1, 1 ], 
##    [ -1, 0, 1 ] ]
##  gap> GeneratingReflections(W);
##  [ (1,4)(2,3)(5,6), (1,3)(2,5)(4,6) ]
##  gap> Size(W);
##  6
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
InstallGlobalFunction(CoxeterGroupPermutingRoots, function(rts, crts)
  local n, C, R, N, rbs, I, perms, W;
  n := Length(rts);
  if Length(crts) <> n then
    Error("CoxeterGroupPermutingRoots: need same number of roots and ",
          "coroots");
  fi;
  if n > 0 and (RankMat(rts) < n or RankMat(crts) < n) then
    Error("CoxeterGroupPermutingRoots: simple roots and coroots must be ",
          "linearly independent");
  fi;
  if n = 0 then
    C := [];
  else
    C := crts * TransposedMat(rts);
  fi;
  if not IsCartanMatrix(C) or
     not IsFiniteCoxeterMatrix(CoxeterMatrixCartanMatrix(C)) then
    Error("CoxeterGroupPermutingRoots: no Cartan matrix of finite type");
  fi;
  R := RootsCartanMatrix(C);
  N := Length(R);
  rbs := Concatenation(R, -R);
  I := IdentityMat(n);
  # action of simple reflections on coefficient vectors
  perms := List([1..n], i->
                PermListList(rbs, List(rbs, a-> a - (a*C[i])*I[i])));
  if n = 0 then
    W := Group(());
  else
    W := Group(perms);
  fi;
  SetGeneratingReflections(W, perms);
  SetCoxeterGenerators(W, perms);
  SetSimpleRoots(W, Immutable(rts));
  SetSimpleCoroots(W, Immutable(crts));
  SetCartanMatrix(W, Immutable(C));
  SetRootsBySimples(W, Immutable(rbs));
  if n > 0 then
    SetRoots(W, Immutable(rbs * rts));
  else
    SetRoots(W, []);
    SetCoroots(W, []);
  fi;
  SetPermsRoots(W, perms);
  SetNrPositiveRoots(W, N);
  SetFilterObj(W, IsPermutingRoots);
  SetFilterObj(W, CanIsLeftDescending);
  if n > 0 then
    SetLieRank(W, Length(rts[1]));
  fi;
  Setter(PrintNameAndArgs)(W, ["CoxeterGroupPermutingRoots", [rts, crts]]);
  return W;
end);

InstallMethod(CorootsBySimples, ["CanGeneratingRoots"],
function(G)
  local gcr, ri;
  gcr := GeneratingCoroots(G);
  if Length(gcr) = 0 then
    return [];
  fi;
  ri := RightInverseMatrix(gcr);
  if ri = fail then
    Error("CorootsBySimples: the generating coroots must be linearly ",
          "independent");
  fi;
  return Coroots(G) * ri;
end);

###########################################################################
##
##  <#GAPDoc Label="SimpleRootsSubsystem">
##  <ManSection >
##  <Oper Arg="W, l" Name="SimpleRootsSubsystem" />
##  <Returns>a list of positions of roots</Returns>
##  <Description>
##  Let <A>W</A> be a finite Coxeter group in <Ref Filt="IsPermutingRoots"/>
##  (without reflection parent) and <A>l</A> a list of positions in
##  <C>Roots(<A>W</A>)</C>. This function returns the positions of the
##  simple roots of the root subsystem of the reflection subgroup generated
##  by the reflections for the roots in <A>l</A>.
##  <P/>
##  If <A>l</A> already describes a set of simple roots of this subsystem,
##  then <A>l</A>  is returned.
##  <Example>
##  gap> W := CoxeterGroup([[2,-1,0],[-1,2,-1],[0,-1,2]]);;  # type A3
##  gap> RootsBySimples(W){[1..NrPositiveRoots(W)]};
##  [ [ 1, 0, 0 ], [ 0, 1, 0 ], [ 0, 0, 1 ], [ 1, 1, 0 ], [ 0, 1, 1 ], 
##    [ 1, 1, 1 ] ]
##  gap> SimpleRootsSubsystem(W, [3, 6]);
##  [ 3, 4 ]
##  gap> SimpleRootsSubsystem(W, [4, 5, 6]);
##  [ 1, 2, 3 ]
##  gap> SimpleRootsSubsystem(W, [1, 6]);
##  [ 1, 5 ]
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
InstallMethod(SimpleRootsSubsystem,
              ["CanSimpleRoots and IsPermutingRoots", "IsList"],
function(W, l)
  local N, refl, gen, orb, res, i, j, n, s;
  N := NrPositiveRoots(W);
  l := Set(l);
  # trivial case (fast handling of parabolic subgroups)
  if IsSubset([1..NrGeneratingRoots(W)], l) then
    return l;
  fi;
  refl := Reflections(W);
  gen := refl{l};
  # positive roots of subsystem
  orb := Filtered(FullOrbits(gen, l), x-> x <= N);
  res := [];
  # first check input
  for i in [1..Length(l)] do
    if l[i] <= N then
      n := 0;
      for j in orb do
        if n < 2 and j^gen[i] > N then
          n := n+1;
        fi;
      od;
      if n = 1 then
        AddSet(res, l[i]);
      fi;
    fi;
  od;
  if res = l then
    return res;
  fi;
  # now the other positive roots of the subsystem
  for i in Difference(orb, l) do
    n := 0;
    s := refl[i];
    for j in orb do
      if n < 2 and j^s > N then
        n := n+1;
      fi;
    od;
    if n = 1 then
      AddSet(res, i);
    fi;
  od;
  # sort as in root list
  return res;
end);

###########################################################################
##
##  <#GAPDoc Label="ReflectionSubgroupPermRoot">
##  <ManSection >
##  <Meth Arg="W, l" Name="ReflectionSubgroup"
##        Label="for finite Coxeter groups permuting roots"/>
##  <Returns>a permutation group</Returns>
##  <Description>
##  Let <A>W</A> be a finite Coxeter group in <Ref Filt="IsPermutingRoots"/>
##  and <A>l</A> a list of positions in <C>Roots(<A>W</A>)</C>. Then the
##  reflection subgroup <C>U</C> generated by the corresponding reflections
##  is returned, it is again a finite Coxeter group in
##  <Ref Filt="IsPermutingRoots"/>. Its simple roots are determined with
##  <Ref Oper="SimpleRootsSubsystem"/>, its roots are ordered as described
##  in <Ref Func="CoxeterGroupPermutingRoots"/>. <P/>
##
##  The elements of <C>U</C> are permutations on the roots of its 
##  reflection parent (see <Ref Attr="ReflectionParent"/>).
##  <Example>
##  gap> W := CoxeterGroup([[2,-1,0],[-1,2,-1],[0,-1,2]]);;  # type A3
##  gap> U := ReflectionSubgroup(W, [1, 6]);;
##  gap> GeneratingRootsInclusion(U); RootsInclusion(U);
##  [ 1, 5 ]
##  [ 1, 5, 6, 7, 11, 12 ]
##  gap> RootsBySimples(U);
##  [ [ 1, 0 ], [ 0, 1 ], [ 1, 1 ], [ -1, 0 ], [ 0, -1 ], [ -1, -1 ] ]
##  gap> V := ReflectionSubgroup(U, [2]);; RootsInclusion(V);
##  [ 5, 11 ]
##  gap> IsIdenticalObj(ReflectionParent(V), W);
##  true
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
InstallMethod(ReflectionSubgroup,
              ["CanSimpleRoots and IsPermutingRoots", "IsList"], 10,
function(W, l)
  local P, J, gens, U, rts, crts, C, R, rbs;
  # W has no reflection parent (see the method delegating to the parent)
  P := W;
  J := SimpleRootsSubsystem(P, l);
  if Set(l) = J and Length(l) = Length(J) then
    J := l;
  fi;
  gens := Reflections(P){J};
  if Length(gens) = 0 then
    U := TrivialSubgroup(P);
  else
    U := SubgroupNC(P, gens);
  fi;
  SetGeneratingReflections(U, gens);
  SetCoxeterGenerators(U, gens);
  SetReflectionParent(U, P);
  SetGeneratingReflectionsInclusion(U, J);
  SetGeneratingRootsInclusion(U, J);
  rts := Roots(P){J};
  crts := Coroots(P){J};
  SetSimpleRoots(U, rts);
  SetSimpleCoroots(U, crts);
  SetGeneratingRoots(U, rts);
  SetGeneratingCoroots(U, crts);
  if Length(J) = 0 then
    C := [];
  else
    C := crts * TransposedMat(rts);
  fi;
  SetCartanMatrix(U, C);
  R := RootsCartanMatrix(C);
  rbs := Concatenation(R, -R);
  SetRootsBySimples(U, rbs);
  SetNrPositiveRoots(U, Length(R));
  if Length(J) > 0 then
    SetRoots(U, rbs * rts);
  else
    SetRoots(U, []);
  fi;
  SetRootsInclusion(U, List(Roots(U), r-> PositionRoot(P, r)));
  SetCoroots(U, Coroots(P){RootsInclusion(U)});
  SetReflections(U, Reflections(P){RootsInclusion(U)});
  SetFilterObj(U, IsPermutingRoots);
  SetFilterObj(U, CanIsLeftDescending);
  return U;
end);

###########################################################################
##
##  <#GAPDoc Label="PermRootParent">
##  <ManSection >
##  <Func Arg="W" Name="PermRootParent" />
##  <Returns>a group</Returns>
##  <Description>
##  For a group <A>W</A> in <Ref Filt="IsPermutingRoots"/> this function 
##  returns its reflection parent (see <Ref Attr="ReflectionParent"/>) if 
##  <A>W</A> was constructed as reflection subgroup, and <A>W</A> itself 
##  otherwise. This is the group on whose roots the elements of <A>W</A> 
##  act as permutations, the positions in <Ref Attr="RootsInclusion"/> refer
##  to the roots of this group.
##  <Example>
##  gap> W := CoxeterGroup("B", 3);;
##  gap> H := ReflectionSubgroup(W, [2, 3]);;
##  gap> PermRootParent(H) = W; PermRootParent(W) = W;
##  true
##  true
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
##  the top reflection parent of a group permuting roots
BindGlobal("PermRootParent", function(W)
  if HasReflectionParent(W) then
    return ReflectionParent(W);
  else
    return W;
  fi;
end);

##  reflection subgroups of groups permuting roots are printed as 
##  ReflectionSubgroup(parent, positions of generating roots in parent)
InstallMethod(PrintNameAndArgs, "for reflection subgroups permuting roots",
              [IsPermutingRoots and HasReflectionParent],
H-> ["ReflectionSubgroup", [ReflectionParent(H), 
                            GeneratingRootsInclusion(H)]]);

InstallMethod(PrintObj, "for reflection subgroups permuting roots",
              [IsPermutingRoots and HasReflectionParent],
function(H)
  Print(PrintString(H));
end);

InstallMethod(PrintString, "for reflection subgroups permuting roots",
              [IsPermutingRoots and HasReflectionParent],
function(H)
  PrintNameAndArgs(H);
  return PrintString(H);
end);

##  fast methods for left descents and length
InstallMethod(IsLeftDescending,
        ["IsPermutingRoots and CanSimpleRoots", "IsPerm", "IsInt"], 100,
function(W, w, i)
  return GeneratingRootsInclusion(W)[i]^w >
         NrPositiveRoots(PermRootParent(W));
end);

InstallMethod(FirstLeftDescending,
        ["IsPermutingRoots and CanSimpleRoots", "IsPerm"], 100,
function(W, w)
  local inc, N, i;
  inc := GeneratingRootsInclusion(W);
  N := NrPositiveRoots(PermRootParent(W));
  for i in [1..Length(inc)] do
    if inc[i]^w > N then
      return i;
    fi;
  od;
  return fail;
end);

InstallMethod(CoxeterLength,
        ["IsPermutingRoots and CanSimpleRoots", "IsPerm"], 100,
function(W, w)
  local N, res, r;
  N := NrPositiveRoots(PermRootParent(W));
  res := 0;
  for r in RootsInclusion(W){[1..NrPositiveRoots(W)]} do
    if r^w > N then
      res := res+1;
    fi;
  od;
  return res;
end);

###########################################################################
##  
##  <#GAPDoc Label="PermRootGroup">
##  <ManSection >
##  <Func Arg="roots[, coroots]" Name="PermRootGroup" 
##        Label="for roots and coroots"/>
##  <Func Arg="roots, eigenvalues" Name="PermRootGroup" 
##        Label="for roots and eigenvalues"/>
##  <Returns>a permutation group</Returns>
##  <Filt Name="IsPermutingRoots" Arg="W" />
##  <Description>
##  This function constructs a finite (complex) reflection group as a 
##  permutation group on its roots, the result is in the filter
##  <Ref Filt="IsPermutingRoots"/>. The generating reflections are given by
##  the list of generating roots <A>roots</A> and either a list of 
##  corresponding <A>coroots</A> or a list of the <A>eigenvalues</A> of 
##  the generating reflections (see <Ref Subsect="ss:SpecEigenValRefl"/>, 
##  in this case the coroots are determined with the standard scalar 
##  product, see <Ref Oper="Coroot"/>). If only <A>roots</A> are given 
##  the reflections have order 2 and the standard scalar product is used.
##  (The group generated by the given reflections must be finite, otherwise
##  this function will run forever.)
##  <P/>
##  The list of all roots <C>Roots(W)</C> is computed as follows: The 
##  generators are 
##  applied in turn to the roots found so far, new roots are appended to 
##  the list. This way the ordering of the roots, and so the generating 
##  permutations, only depend on the Cartan matrix of the generating roots 
##  and coroots. <P/>
##  
##  The groups in the filter <Ref Filt="IsPermutingRoots"/> are finite 
##  reflection groups with generating roots whose elements are the 
##  permutations of the roots of a reflection group (the group itself or 
##  its reflection parent, see <Ref Func="PermRootParent"/>) induced by the
##  matrices of the reflection representation. The generating roots need 
##  not be linearly independent (for example for <M>G(4,2,2)</M>).
##  <P/>
##  
##  Usually, such groups are constructed with <Ref Func="CoxeterGroup" 
##  Label="for a Cartan matrix"/> or <Ref Func="ComplexReflectionGroup" Label="for a Shephard-Todd number"/>.
##  <Example><![CDATA[
##  gap> W := PermRootGroup([[1,0],[-1,1]], [1/3, 1/2]);   # G(3,1,2)
##  <reflection group with 2 generating reflections>
##  gap> Size(W);
##  18
##  gap> Length(Roots(W));
##  24
##  gap> EigenvaluesGeneratingReflections(W);
##  [ E(3), -1 ]
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
InstallGlobalFunction(PermRootGroup, function(roots, arg...)
  local n, coroots, ev, mats, rts, refl, newroots, j, r, y, p, perms, W;
  n := Length(roots);
  if n = 0 then
    Error("PermRootGroup: need at least one root");
  fi;
  if Length(arg) > 0 and Length(arg[1]) > 0 and IsList(arg[1][1]) then
    coroots := arg[1];
  else
    if Length(arg) > 0 then
      ev := arg[1];
    else
      ev := ListWithIdenticalEntries(n, 1/2);
    fi;
    coroots := List([1..n], i-> Coroot(roots[i], ev[i]));
  fi;
  mats := List([1..n], i-> ReflectionMatrix(roots[i], coroots[i]));
  rts := ShallowCopy(roots);
  refl := List([1..n], i-> []);
  # the root ordering as in CHEVIE's PermRootGroupNC
  newroots := true;
  while newroots do
    newroots := false;
    for j in [1..n] do
      r := Length(rts);
      for y in List(rts{[Length(refl[j])+1..r]}, v-> v * mats[j]) do
        p := Position(rts{[1..r]}, y);
        if p = fail then 
          Add(rts, y);
          newroots := true;
          p := Length(rts);
        fi;
        Add(refl[j], p);
      od;
    od;
  od;
  perms := List(refl, PermList);
  W := Group(perms);
  SetGeneratingReflections(W, perms);
  SetGeneratingRoots(W, Immutable(roots));
  SetGeneratingCoroots(W, Immutable(coroots));
  SetMatricesGeneratingReflections(W, mats);
  SetRoots(W, Immutable(rts));
  SetPermsRoots(W, perms);
  SetFilterObj(W, IsPermutingRoots);
  SetLieRank(W, Length(roots[1]));
  Setter(PrintNameAndArgs)(W, ["PermRootGroup", 
                                Concatenation([roots], arg)]);
  return W;
end);

###########################################################################
##  
##  <#GAPDoc Label="ReflectionRepresentationMatrix">
##  <ManSection >
##  <Oper Arg="W, w" Name="ReflectionRepresentationMatrix" />
##  <Oper Arg="W, M" Name="ElementReflectionRepresentationMatrix" />
##  <Returns>a matrix, a group element or <K>fail</K></Returns>
##  <Description>
##  For a group <A>W</A> in <Ref Filt="IsPermutingRoots"/> and an element 
##  <A>w</A> of <A>W</A> the first operation returns the matrix of 
##  <A>w</A> in the reflection representation of <A>W</A>, that is the 
##  matrix which maps each root <C>Roots(<A>W</A>)[i]</C> to 
##  <C>Roots(<A>W</A>)[i^<A>w</A>]</C> (acting on row vectors from the 
##  right) and which fixes the common kernel of the coroots of <A>W</A>.
##  <P/>
##  The second operation is the inverse, for a matrix <A>M</A> it returns 
##  the element of <A>W</A> with this matrix, or <K>fail</K> if there is 
##  no such element.
##  <P/>
##  For groups whose elements are already the matrices of the reflection 
##  representation (for example in <Ref Filt="IsStandardReflectionGroup"/>) 
##  these operations return their argument.
##  <Example>
##  gap> W := CoxeterGroup("A", 2);;
##  gap> w := LongestCoxeterElement(W);;
##  gap> M := ReflectionRepresentationMatrix(W, w);
##  [ [ 0, -1 ], [ -1, 0 ] ]
##  gap> ElementReflectionRepresentationMatrix(W, M) = w;
##  true
##  gap> List(GeneratingReflections(W), s-> 
##  >      ReflectionRepresentationMatrix(W, s)) = 
##  >    MatricesGeneratingReflections(W);
##  true
##  gap> W := ComplexReflectionGroup(3, 3, 3);;
##  gap> ReflectionRepresentationMatrix(W, W.1*W.2*W.3);
##  [ [ E(3)^2, 0, 0 ], [ 0, 0, E(3) ], [ 0, 1, 0 ] ]
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
###########################################################################
##
##  <#GAPDoc Label="BasisForReflectionRepresentation">
##  <ManSection >
##  <Attr Arg="W" Name="BasisForReflectionRepresentation" />
##  <Returns>a record</Returns>
##  <Description>
##  For a reflection group <A>W</A> with generating roots this attribute 
##  describes the basis of the space <M>V</M> of the reflection 
##  representation which is used by <Ref 
##  Oper="ReflectionRepresentationMatrix"/>. The result is a record with 
##  components <C>roots</C> (the positions in <Ref Attr="Roots"/> of a 
##  maximal linearly independent subset of the generating roots, see <Ref 
##  Attr="IndependentRoots"/>), <C>ext</C> (a basis of the common kernel of 
##  the coroots, see <Ref Attr="BaseExtensionRoots"/>) and <C>inverse</C>
##  (the inverse of the matrix whose rows are these roots followed by 
##  <C>ext</C>).
##  <Example>
##  gap> W := CoxeterGroup("A", 2);;
##  gap> BasisForReflectionRepresentation(W);
##  rec( ext := [  ], inverse := [ [ 1, 0 ], [ 0, 1 ] ], roots := [ 1, 2 ] )
##  gap> W := ReflectionSubgroup(CoxeterGroup("B", 3), [2, 3]);;
##  gap> BasisForReflectionRepresentation(W);
##  rec( ext := [ [ 3, 2, 1 ] ], 
##    inverse := [ [ -2/3, -1/3, 1/3 ], [ 1, 0, 0 ], [ 0, 1, 0 ] ], 
##    roots := [ 1, 2 ] )
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
##  a basis of V consisting of linearly independent roots (positions in
##  Roots(W)) and a basis of the common kernel of the coroots, and the 
##  inverse of the corresponding matrix
InstallMethod(BasisForReflectionRepresentation, ["CanGeneratingRoots"],
function(W)
  local ind, ext, B;
  # positions in Roots(W), which starts with the generating roots
  ind := IndependentRoots(W);
  ext := BaseExtensionRoots(W)[1];
  B := Concatenation(Roots(W){ind}, ext);
  return rec(roots := ind, ext := ext, inverse := B^-1);
end);

InstallMethod(ReflectionRepresentationMatrix, 
              ["IsPermutingRoots", "IsPerm"],
function(W, w)
  local B, rts, inc, res;
  B := BasisForReflectionRepresentation(W);
  rts := Roots(PermRootParent(W));
  inc := RootsInclusion(W);
  # images of roots, inclusion needed for reflection subgroups
  res := List(B.roots, i-> rts[inc[i]^w]);
  Append(res, B.ext);
  return B.inverse * res;
end);

InstallMethod(ReflectionRepresentationMatrix, 
              ["CanGeneratingRoots and IsMatrixGroup", "IsMatrix"],
function(W, w)
  return w;
end);

InstallMethod(ElementReflectionRepresentationMatrix, 
              ["IsPermutingRoots", "IsMatrix"],
function(W, M)
  local P, rts, inc, gr, im, w;
  P := PermRootParent(W);
  rts := Roots(P);
  inc := RootsInclusion(W);
  gr := [1..NrGeneratingRoots(W)];
  im := List(Roots(W){gr}, r-> PositionRoot(P, r*M));
  if fail in im then
    return fail;
  fi;
  w := RepresentativeAction(W, inc{gr}, im, OnTuples);
  if w = fail or ReflectionRepresentationMatrix(W, w) <> M then
    return fail;
  fi;
  return w;
end);

InstallMethod(ElementReflectionRepresentationMatrix, 
              ["CanGeneratingRoots and IsMatrixGroup", "IsMatrix"],
function(W, M)
  if M in W then
    return M;
  fi;
  return fail;
end);

###########################################################################
##  
##  <#GAPDoc Label="ReflectionSubgroupPermRootGroup">
##  <ManSection >
##  <Meth Arg="W, l" Name="ReflectionSubgroup" 
##        Label="for reflection groups permuting roots"/>
##  <Returns>a permutation group</Returns>
##  <Description>
##  Let <A>W</A> be a group in <Ref Filt="IsPermutingRoots"/> (and not a 
##  finite Coxeter group, see <Ref Meth="ReflectionSubgroup" 
##  Label="for finite Coxeter groups permuting roots"/>) and <A>l</A> a 
##  list of positions in <C>Roots(<A>W</A>)</C>. Then the reflection 
##  subgroup <C>U</C> generated by the corresponding reflections is 
##  returned, with the roots and coroots in <A>l</A> as generating roots 
##  and coroots. The roots of <C>U</C> are 
##  ordered as described in <Ref Func="PermRootGroup" 
##  Label="for roots and coroots"/>, the elements of <C>U</C> are 
##  permutations of the roots of the reflection parent.
##  <P/>
##  (Currently, the reflection type of <C>U</C> is only determined if its
##  Cartan matrix is the Cartan matrix of a finite Coxeter group, otherwise
##  <C>ReflectionType(U)</C> returns <K>fail</K>. The recognition of the 
##  types of complex reflection groups will be added later.)
##  <Example><![CDATA[
##  gap> W := ComplexReflectionGroup(31);;
##  gap> U := ReflectionSubgroup(W, [1, 2, 3]);;
##  gap> Size(U); RootsInclusion(U){[1..10]};
##  16
##  [ 1, 2, 3, 6, 7, 8, 10, 11, 12, 15 ]
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
InstallMethod(ReflectionSubgroup, ["IsPermutingRoots", "IsList"], 5,
function(W, l)
  local P, R, inc, gens, U;
  # W has no reflection parent (see the method delegating to the parent)
  P := W;
  if Length(l) = 0 then
    U := TrivialSubgroup(P);
    SetGeneratingReflections(U, []);
    SetReflectionParent(U, P);
    SetGeneratingRoots(U, []);
    SetGeneratingCoroots(U, []);
    SetRoots(U, []);
    SetCoroots(U, []);
    SetRootsInclusion(U, []);
    SetGeneratingRootsInclusion(U, []);
    SetGeneratingReflectionsInclusion(U, []);
    SetReflectionType(U, []);
    return U;
  fi;
  # this group gives the ordering of the roots of the subgroup
  R := PermRootGroup(Roots(P){l}, Coroots(P){l});
  inc := List(Roots(R), r-> PositionRoot(P, r));
  gens := Reflections(P){l};
  U := SubgroupNC(P, gens);
  SetGeneratingReflections(U, gens);
  SetReflectionParent(U, P);
  SetGeneratingReflectionsInclusion(U, l);
  SetGeneratingRootsInclusion(U, l);
  SetGeneratingRoots(U, GeneratingRoots(R));
  SetGeneratingCoroots(U, GeneratingCoroots(R));
  SetMatricesGeneratingReflections(U, MatricesGeneratingReflections(R));
  SetRoots(U, Roots(R));
  SetCoroots(U, Coroots(R));
  SetPermsRoots(U, PermsRoots(R));
  SetRootsInclusion(U, inc);
  SetLieRank(U, LieRank(P));
  SetFilterObj(U, IsPermutingRoots);
  return U;
end);

##  type of groups permuting roots, if they are Coxeter groups
InstallMethod(ReflectionType, "for groups permuting roots", 
              [IsPermutingRoots], -10,
function(W)
  local C, t;
  if CanSimpleRoots(W) then
    TryNextMethod();
  fi;
  if NrGeneratingRoots(W) = 0 then
    return [];
  fi;
  C := CartanMatrix(W);
  if ForAny(C, r-> ForAny(r, x-> GaloisCyc(x, -1) <> x)) then
    return fail;
  fi;
  t := ReflectionTypeCartanMatrix(C);
  if t = fail or ForAny(t, a-> IsBound(a.affine)) then
    return fail;
  fi;
  return t;
end);

##  fallback
InstallMethod(ReflectionType, "fallback", [CanGeneratingReflections], -100,
W-> fail );
