############################################################################
##  
#W  LeftDesc.gi          GAP package ReflectionGroups          Frank Lübeck
##  
##  The files lib/LeftDesc.g{d,i} contain basic functions  for Coxeter 
##  groups which allow to decide if multiplication by a  generator makes 
##  an element shorter.
##  


###########################################################################
##  
##  <#GAPDoc Label="CanIsLeftDescending">
##  <ManSection >
##  <Heading>Functions for left descent</Heading>
##  <Filt Arg="W" Name="CanIsLeftDescending" Type="category"/>
##  <Returns><K>true</K> or <K>false</K></Returns>
##  <Oper Arg="W, w, i" Name="IsLeftDescending" />
##  <Returns><K>true</K> or <K>false</K></Returns>
##  <Oper Arg="W, w" Name="FirstLeftDescending" />
##  <Returns>an integer or <K>fail</K></Returns>
##  <Oper Arg="W, w" Name="LeftDescentSet" />
##  <Returns>list of integers</Returns>
##  <Oper Arg="W, w" Name="RightDescentSet" />
##  <Returns>list of integers</Returns>
##  <Description>
##  <Ref Filt="CanIsLeftDescending"/> is a basic filter in the 
##  &ReflectionGroups; package. It indicates that for the  group <A>W</A> there is a method for
##  the  operation <Ref  Oper="IsLeftDescending"/>.  This operation  returns
##  true if for the group  <A>W</A> in <Ref Filt="CanIsLeftDescending"/>, an
##  element <M><A>w</A> \in <A>W</A></M> and a position <A>i</A> of <M>s</M>
##  in  the list  of  Coxeter  generators of  <A>W</A>  the  length of  <M>s
##  <A>w</A></M> is smaller than the length of <A>w</A>.
##  <P/>
##  <Ref Oper="FirstLeftDescending"/> returns the smallest integer such that
##  <C>IsLeftDescending(W,  w, i)</C>  returns <K>true</K>;  if there  is no
##  such  integer, that  is  if  <M><A>w</A> =  1</M>,  then  the result  is
##  <K>fail</K>.
##  <P/>
##  <Ref  Oper="LeftDescentSet"/>  returns  the  list of  all  positions  of
##  the  Coxeter  generators  in  the  left descent  set  of  <A>w</A>.  And
##  <C>RightDescentSet(W, w) = LeftDescentSet(W, w^-1)</C>.
##  <Example><![CDATA[
##  gap> coxmat := [[1,5,4],[5,1,3],[4,3,1]];;
##  gap> g := CoxeterGroupAsStandardReflectionGroup(coxmat);
##  <Coxeter group with 3 generators>
##  gap> w := Product(CoxeterGenerators(g){[1,2,3,2,1,2,3,1,2,1,3,1,2]});;
##  gap> CanIsLeftDescending(g);
##  true
##  gap> IsLeftDescending(g, w, 2);
##  false
##  gap> FirstLeftDescending(g, w);
##  1
##  gap> LeftDescentSet(g, w);
##  [ 1 ]
##  gap> RightDescentSet(g, w);
##  [ 2 ]
##  gap> FirstLeftDescending(g, One(g));
##  fail
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
InstallMethod(FirstLeftDescending, 
        ["CanIsLeftDescending", "IsMultiplicativeElement"],
function(W, x)
  local i;
  i := 1;
  while i <= NrGeneratingReflections(W) do
    if IsLeftDescending(W, x, i) then
      return i;
    fi;
    i := i+1;
  od;
  return fail;
end);

InstallMethod(LeftDescentSet, 
        ["CanIsLeftDescending", "IsMultiplicativeElement"],
function(W, x)
  local   i, res;
  res := [];
  for  i in [1.. NrGeneratingReflections(W)] do
    if IsLeftDescending(W, x, i) then
      Add(res, i);
    fi;
  od;
  return res;
end);

InstallMethod(RightDescentSet, 
        ["CanIsLeftDescending", "IsMultiplicativeElementWithInverse"],
function(W, x)
  return LeftDescentSet(W, x^-1);
end);

###########################################################################
##  
##  <#GAPDoc Label="CoxeterLength">
##  <ManSection >
##  <Oper Arg="W, w" Name="CoxeterLength" />
##  <Returns>an integer</Returns>
##  <Description>
##  For a group <A>W</A> in <Ref Filt="CanIsLeftDescending"/> and an element
##  <M><A>w</A> \in <A>W</A></M> this function returns the Coxeter length of
##  <A>w</A>.
##  <Example><![CDATA[
##  gap> mat := [[1,-1,0,0],[0,1,-1,0],[0,0,1,-1]];;
##  gap> g := CoxeterGroupAsStandardReflectionGroup(mat, mat);
##  <Coxeter group of type A3>
##  gap> w := Product(CoxeterGenerators(g){[3,1,2,3,1,2,1,3,2]});;
##  gap> CoxeterLength(g, w);
##  3
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
InstallMethod(CoxeterLength, 
        ["CanIsLeftDescending", "IsMultiplicativeElementWithInverse"],
function(W, x)
  local gens, res, i;
  gens := CoxeterGenerators(W);
  res := 0;
  i := FirstLeftDescending(W, x);
  while i <> fail do
    x := gens[i] * x;
    res := res + 1;
    i := FirstLeftDescending(W, x);
  od;
  return res;
end);

###########################################################################
##  
##  <#GAPDoc Label="ReducedRightCosetRepresentative">
##  <ManSection >
##  <Oper Arg="U, w" Name="ReducedRightCosetRepresentative" />
##  <Returns>a group element</Returns>
##  <Description>
##  The  arguments  <A>U</A> and  <A>w</A>  must  be a  reflection  subgroup
##  and   an  element,   respectively,   of  a   group   <M>W</M>  in   <Ref
##  Filt="CanCoxeterGenerators"/>. The reflection  subgroup <A>U</A> must be
##  in <Ref  Filt="CanIsLeftDescending"/>. This  function returns the unique
##  element in <M>W</M> of shortest length in the right coset <A>U w</A>.
##  <P/>
##  The algorithm is based on <Cite Key="Dye90" Where="Cor. 3.4"/>.
##  <Example><![CDATA[
##  gap> mat := [[1,-1,0,0],[0,1,-1,0],[0,0,1,-1]];;
##  gap> g := CoxeterGroupAsStandardReflectionGroup(mat, mat);
##  <Coxeter group of type A3>
##  gap> u := ReflectionSubgroup(g, [2,3]);
##  <Coxeter group with 2 generators>
##  gap> w := Product(CoxeterGenerators(g){[3,2,2,1,2,1,3,2]});;
##  gap> CoxeterLength(g, w);
##  6
##  gap> w in u;
##  false
##  gap> x := ReducedRightCosetRepresentative(u, w);
##  [ [ 0, 0, 0, 1 ], [ 1, 0, 0, 0 ], [ 0, 1, 0, 0 ], [ 0, 0, 1, 0 ] ]
##  gap> x in u * w;
##  true
##  gap> CoxeterLength(g, x);
##  3
##  gap> SortedList(List(u*w, a-> CoxeterLength(g, a)));
##  [ 3, 4, 4, 5, 5, 6 ]
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
InstallMethod(IsLeftDescending, 
   ["IsStandardParabolicSubgroup and CanIsLeftDescending", 
    "IsMultiplicativeElement", "IsInt"],
function(W, x, i)
  # parabolic case by delegation to parent
  return IsLeftDescending(ReflectionParent(W), x, 
                 GeneratingReflectionsInclusion(W)[i]);
end);
InstallMethod(IsLeftDescending, 
   ["HasReflectionParent and CanIsLeftDescending", 
    "IsMultiplicativeElement", "IsInt"],
function(W, x, i)
  local P;
  # general case using [Dye90, 3.4]: s is left descending for x iff 
  # s x < x in parent
  P := ReflectionParent(W);
  return CoxeterLength(P, x) > CoxeterLength(P, GeneratingReflections(W)[i]*x);
end);

InstallMethod(ReducedRightCosetRepresentative, 
        ["CanIsLeftDescending", "IsMultiplicativeElement"],
function( W, w ) 
  local   gen,  rr,  i;
  gen := CoxeterGenerators(W);
  while true  do
    i := FirstLeftDescending(W, w);
    if i=fail then 
      return w;
    fi;
    w := gen[i] * w;
  od;
end);

###########################################################################
##  
##  <#GAPDoc Label="ReducedDoubleCosetRepresentative">
##  <ManSection >
##  <Oper Arg="U, w, V" Name="ReducedDoubleCosetRepresentative" />
##  <Returns>a group element</Returns>
##  <Description>
##  The arguments <A>U</A> and <A>V</A> must  be reflection subgroups of a
##  group  <M>W</M> in  <Ref  Filt="CanCoxeterGenerators"/>. The  reflection
##  subgroups must  be in  <Ref Filt="CanIsLeftDescending"/>.  This function
##  returns for an element <A>w</A> in <M>W</M> a shortest representative of
##  the double coset <A>U w V</A>.
##  <Example><![CDATA[
##  gap> mat := [[1,-1,0,0],[0,1,-1,0],[0,0,1,-1]];;
##  gap> g := CoxeterGroupAsStandardReflectionGroup(mat, mat);
##  <Coxeter group of type A3>
##  gap> u := ReflectionSubgroup(g, [2,3]);;
##  gap> v := ReflectionSubgroup(g, [1,3]);;
##  gap> dc := DoubleCosets(g, u, v);;
##  gap> List(dc, c->ReducedDoubleCosetRepresentative(u, Representative(c), v));
##  [ [ [ 1, 0, 0, 0 ], [ 0, 1, 0, 0 ], [ 0, 0, 1, 0 ], [ 0, 0, 0, 1 ] ], 
##    [ [ 0, 0, 1, 0 ], [ 1, 0, 0, 0 ], [ 0, 1, 0, 0 ], [ 0, 0, 0, 1 ] ] ]
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
InstallMethod(ReducedDoubleCosetRepresentative, 
      ["CanIsLeftDescending", "IsMultiplicativeElement", "CanIsLeftDescending"],
function( U, w, V ) 
  local genV, wi, i;
  genV := CoxeterGenerators(V);
  w := ReducedRightCosetRepresentative(U, w);
  wi := w^-1;
  while true  do
    i := FirstLeftDescending(V, wi);
    if i=fail then 
      break;
    fi;
    w := w * genV[i];
    wi := genV[i] * wi;
  od;
  if w = ReducedRightCosetRepresentative(U, w) then
    return w;
  else
    # recursion not needed when U, V are standard parabolic; but in general?
    return ReducedDoubleCosetRepresentative(U, w, V);
  fi;
end);


###########################################################################
##  
##  <#GAPDoc Label="IsPositiveRoot">
##  <ManSection >
##  <Oper Arg="W, r" Name="IsPositiveRoot" />
##  <Returns><K>true</K> or <K>false</K></Returns>
##  <Description>
##  For a group <A>W</A> in <Ref Filt="CanSimpleRoots"/> and a root <A>r</A>
##  of <A>W</A> this function returns  <K>true</K> if <A>r</A> is a positive
##  root,  that is  a non-negative  linear combination  of the  simple roots
##  (otherwise <M>-<A>r</A></M> is a positive root).
##  <P/>
##  If the coordinates of the roots involve cyclotomic numbers which are not
##  rational, then  it is  not obvious  how to  decide if  a real  number is
##  positive.  We  use the  utility  functions for numerical  approximations
##  provided by this package for  this task,  see  <Ref Sect="sec:Decimal"/>
##  and <Ref Func="HasPositiveRealPartCyc"/>.
##  <P/>
##  This     is     the    key     function     for     the    method     of
##  <Ref      Oper="IsLeftDescending"/>     for      groups     in      <Ref
##  Filt="IsStandardReflectionGroup"/>.
##  <Example>
##  gap> g := CoxeterGroupAsStandardReflectionGroup([[1,8],[8,1]]);;
##  gap> r := SimpleRoots(g)[1];;
##  gap> for i in [2,1,2] do r := r * CoxeterGenerators(g)[i]; od;
##  gap> r;
##  [ 1+E(8)-E(8)^3, E(16)+E(16)^3-E(16)^5-E(16)^7 ]
##  gap> IsPositiveRoot(g, r);
##  true
##  gap> IsPositiveRoot(g, -r);
##  false
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
##  (internal) a matrix which maps roots to their coefficients with 
##  respect to the simple roots, or fail if the simple roots are the 
##  standard basis
InstallMethod(CHEVIE_SimpleRootsRightInverse, ["CanSimpleRoots"], 
function(W)
  local sr;
  sr := SimpleRoots(W);
  if Length(sr) = 0 or 
     (ForAll(sr, a-> Length(a) = Length(sr)) and sr = sr^0) then
    return fail;
  fi;
  return RightInverseMatrix(sr);
end);

InstallMethod(IsPositiveRoot, ["CanSimpleRoots", "IsVector"], 
function(W, r)
  local inv, j;
  inv := CHEVIE_SimpleRootsRightInverse(W);
  if inv <> fail then
    r := r * inv;
  fi;
  j := PositionNonZero(r);
  if j > Length(r) then
    Error("IsPositiveRoot: the zero vector is not a root");
  fi;
  if IsRat(r[j]) then
    return r[j] > 0;
  fi;
  return HasPositiveRealPartCyc(r[j]);
end);

##  for finite groups permuting roots we can just look up the position
InstallMethod(IsPositiveRoot, ["CanSimpleRoots and IsPermutingRoots", 
        "IsVector"], 
function(W, r)
  local p;
  p := PositionRoot(W, r);
  if p = fail then
    TryNextMethod();
  fi;
  return p <= NrPositiveRoots(W);
end);

InstallMethod(IsLeftDescending, ["IsStandardReflectionGroup",
                                  "IsMultiplicativeElement", "IsInt"],
function(W, w, i)
  return not IsPositiveRoot(W, SimpleRoots(W)[i]*w);
end);
# from this method we get implication
InstallTrueMethod(CanIsLeftDescending, IsStandardReflectionGroup);

