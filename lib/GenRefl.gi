############################################################################
##  
#W  GenRefl.gi           GAP package ReflectionGroups          Frank Lübeck
##  
##  The files  prg/GenRefl.g{d,i} contain basic  functions for all  kinds of
##  reflection groups: accessing generating reflections and the basic 
##  functions for creating reflection subgroups. Groups  which don't  have additional information  about their
##  generating  reflections  are certainly  not  very  useful as  reflection
##  groups.
##  

###########################################################################
##  
##  <#GAPDoc Label="ReflectionGroup">
##  <ManSection >
##  <Oper Arg="obj" Name="ReflectionGroup" />
##  <Meth Arg="gens" Name="ReflectionGroup" Label="for group elements"/>
##  <Returns>a reflection group</Returns>
##  <Description>
##  This operation is  either used to create a reflection  group from a list
##  <A>gens</A> of  group elements or  to find the  corresponding reflection
##  group from a related object  (e.g., from a <Ref Func="ReflectionCoset"/>).
##  <P/>
##  
##  In  the first  case the  generator list  <A>gens</A> must  be a  list of
##  generating reflections  (this is not  checked). Then this call  does the
##  same  as  <C>Group(<A>gens</A>)</C>,  except  that  the  attribute  <Ref
##  Attr="GeneratingReflections"/> is set in addition.
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
InstallMethod(ReflectionGroup, ["IsList"], function(gens)
  local res;
  res := Group(gens);
  SetGeneratingReflections(res, GeneratorsOfGroup(res));
  Setter(PrintNameAndArgs)(res, ["ReflectionGroup", [gens]]);
  return res;
end);
# with identity element, needed for case of empty gens
InstallOtherMethod(ReflectionGroup, ["IsList", "IsObject"], function(gens, id)
  local res;
  res := Group(gens, id);
  SetGeneratingReflections(res, GeneratorsOfGroup(res));
  Setter(PrintNameAndArgs)(res, ["ReflectionGroup", [gens, id]]);
  return res;
end);

##  Viewing reflection groups: methods for more special groups (e.g., with
##  known reflection type) should be installed with higher rank.
InstallMethod(ViewString, "for reflection groups", 
              [CanGeneratingReflections], SUM_FLAGS,
function(W)
  local n;
  n := NrGeneratingReflections(W);
  if n = 1 then
    return "<reflection group with 1 generating reflection>";
  fi;
  return Concatenation("<reflection group with ", String(n), 
                       " generating reflections>");
end);
InstallMethod(ViewObj, "for reflection groups", 
              [CanGeneratingReflections], SUM_FLAGS,
function(W)
  Print(ViewString(W));
end);

############################################################################
##  
##  <#GAPDoc Label="Reflections">
##  <ManSection >
##  <Attr Arg="W" Name="Reflections" />
##  <Returns>list of group elements</Returns>
##  <Description>
##  For  a group  <A>W</A>  in  <Ref Filt="CanGeneratingReflections"/>  this
##  attribute returns a  list containing all reflections  of <A>W</A>. These
##  are  by definition  all  elements  of <A>W</A>  which  are conjugate  to
##  one  of  the generating  reflections  or  to  one of  their  non-trivial
##  powers.  This list  always  starts with  the  generating reflections  of
##  <A>W</A>, in  certain cases it may contain repeated elements (see, e.g.,
##  <Ref Attr="Reflections" Label="for CanGeneratingRoots" />). <P/>
##  
##  Do  not  call this  function  on  a group  with  an  infinite number  of
##  reflections.
##  
##  <Example>
##  gap> W := ReflectionGroup([(1,2),(2,3),(3,4)]);; Reflections(W); 
##  [ (1,2), (2,3), (3,4), (1,3), (2,4), (1,4) ]
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
InstallMethod(Reflections, ["CanGeneratingReflections"], function(G)
  local   gr, start, a, b, one;
  gr := GeneratingReflections(G);
  start := ShallowCopy(gr);
  one := One(G);
  for a in gr do
    b := a*a;
    while b <> one do
      if not b in start then 
        Add(start, b);
      fi;
      b := b*a;
    od;
  od;
  return FullOrbits(gr, start);
end);

###########################################################################
##  
#F  ReflectionParent( W )           [Attr]
##  
##  <#GAPDoc Label="ReflectionParent">
##  <ManSection >
##  <Attr Arg="U" Name="ReflectionParent" />
##  <Returns>a reflection (over-)group</Returns>
##  <Description>
##  
##  Each reflection subgroup  <A>U</A> stores its reflection parent
##  in the attribute <Ref Attr="ReflectionParent"/>.
##  The &ReflectionGroups; functions try to deduce information about a 
##  reflection subgroup from its reflection parent.
##  <P/>
##  If <C>W</C> is the group given as argument of <Ref
##  Oper="ReflectionSubgroup"/> then the reflection parent of the result is
##  <C>W</C> if <C>W</C> has no reflection parent, and otherwise the 
##  reflection parent of <C>W</C>. So, a reflection parent never has a 
##  reflection parent itself.
##  
##  <Example>
##  gap> s5 := Group((1,2,3,4,5),(1,2,3,4));;   
##  gap> W := Subgroup(s5, [(1,2,3,4),(2,3,4)]);;
##  gap> Setter(GeneratingReflections)(W, [(1,2),(2,3),(3,4)]);
##  gap> Parent(W) = s5; HasReflectionParent(W);
##  true
##  false
##  gap> U := ReflectionSubgroup(W, [2, 3]);;
##  gap> U2 := ReflectionSubgroup(U, [2]);;
##  gap> ReflectionParent(U) = W; IsIdenticalObj(ReflectionParent(U2), W);
##  true
##  true
##  gap> GeneratingReflections(U2);
##  [ (3,4) ]
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  

###########################################################################
##  
##  <#GAPDoc Label="GeneratingReflections">
##  <ManSection >
##  <Attr Arg="W" Name="GeneratingReflections" />
##  <Returns>list of group elements</Returns>
##  <Attr Arg="W" Name="OrdersGeneratingReflections" />
##  <Returns>list of element orders</Returns>
##  <Attr Arg="W" Name="NrGeneratingReflections" />
##  <Returns>a non-negative integer</Returns>
##  
##  <Description>
##  The  argument <A>W</A>  for these  operations must  be a  group in  <Ref
##  Filt="CanGeneratingReflections"/>.  The  first   operation  returns  the
##  generating reflections as  list of group elements,  the second operation
##  returns a list  of corresponding element orders and  the third operation
##  returns the length of these lists. <P/>
##  
##  In the example we create the  symmetric group <M>S_4</M> as a reflection
##  group. Here  the group  stores the  generating reflections  but actually
##  there  is  not much  one can  do with them. It is more useful to create
##  this group as Coxeter group, see <Ref Func="CoxeterGroup" 
##  Label="for a Cartan matrix"/>.
##  
##  <Example><![CDATA[
##  gap> W := ReflectionGroup([(1,2),(2,3),(3,4)]);
##  <reflection group with 3 generating reflections>
##  gap> GeneratingReflections(W);
##  [ (1,2), (2,3), (3,4) ]
##  gap> OrdersGeneratingReflections(W);
##  [ 2, 2, 2 ]
##  gap> NrGeneratingReflections(W);
##  3]]>
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
InstallMethod(NrGeneratingReflections, ["CanGeneratingReflections"],
function(G) 
  return Length(GeneratingReflections(G)); 
end);

##  orders of generators by inspection
InstallMethod(OrdersGeneratingReflections, ["CanGeneratingReflections"],
function(G)
  return List(GeneratingReflections(G), Order);
end);
       
###########################################################################
##  
##  <#GAPDoc Label="ReflectionSubgroupGeneric">
##  <ManSection >
##  <Heading>Creating reflection subgroups</Heading>
##  <Oper Arg="W, poss" Name="ReflectionSubgroup" />
##  <Func Arg="W, elts" Name="ReflectionSubgroupByElements" />
##  <Returns>a reflection subgroup</Returns>
##  <Description>
##  
##  These  functions   return  subgroups  of   a  group  <A>W</A>   in  <Ref
##  Filt="CanGeneratingReflections"/> which are generated by a subset of its
##  reflections, therefore these are reflection groups themselves. <P/>
##  
##  The  two variants  provide two ways to specify the reflections which
##  generate the subgroup. The first gets a list <A>poss</A> of positions of
##  these generators in the list <Ref Func="Reflections" /><C>(<A>W</A>)</C>
##  (which starts with the list  of generating reflections of <A>W</A>). For
##  the second the  argument <A>elts</A> must be a list of elements of 
##  <A>W</A> which are reflections.<P/>
##  
##  A reflection subgroup in &ReflectionGroups; has an attribute <Ref
##  Attr="ReflectionParent"/> which stores  the  reflection  group <A>W</A>,
##  or the reflection parent of <A>W</A> if <A>W</A> is itself a reflection 
##  subgroup. <P/>
##  
##  A  reflection   subgroup  can  be   asked  for  the  embedding   of  its
##  reflections   into   those   of   the  reflection   parent,   see   <Ref
##  Attr="ReflectionsInclusion"/> and  <Ref Attr="ReflectionsRestriction"/>.
##  <P/>
##  
##  Note that it can happen that  the generating reflections of the returned
##  subgroup may not be the reflections given in the argument.
##  
##  <Example>
##  gap> W := ReflectionGroup([(1,2), (2,3), (3,4)]);;
##  gap> Reflections(W);
##  [ (1,2), (2,3), (3,4), (1,3), (2,4), (1,4) ]
##  gap> U := ReflectionSubgroupByElements(W, [(2,3), (1,4)]);;
##  gap> GeneratingReflectionsInclusion(U);
##  [ 2, 6 ]
##  gap> U2 := ReflectionSubgroup(U, [2]);;
##  gap> GeneratingReflections(U2);
##  [ (1,4) ]
##  </Example>
##  
##  These functions can be used for  groups <A>W</A> with an infinite number
##  of reflections as long as the  generators of the subgroup are generating
##  reflections of <A>W</A>.
##  
##  (Note  for  programmers: <Ref Oper="ReflectionSubgroup"/> is an
##  operation, so that further methods can be installed for more kinds
##  of reflection groups. The other function generically reduces to this
##  operation.)
##  
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  

##  CHEVIE_ReflectionSubgroupBasic: 2nd arg is list of positions in Reflections(..).
##  In the basic case we just create the corresponding subgroup. Function
##  can be used in other methods which do additional work.
InstallGlobalFunction(CHEVIE_ReflectionSubgroupBasic, function(G, l)
  local   pgr,  lr,  genr,  gincl,  res;
  pgr := [1..NrGeneratingReflections(G)];
  if IsSubset(pgr, l) then
    if Length(Set(l))<>Length(l) then
      l := Set(l);
    fi;
    genr := GeneratingReflections(G){l};
  else
    genr := Reflections(G){l};
  fi;
  gincl := l;
  # here the 'NC' is important in case of infinite groups
  res := SubgroupNC(G, genr);
  SetGeneratingReflections(res, genr);
  SetReflectionParent(res, G);
  SetGeneratingReflectionsInclusion(res, gincl);
  return res;
end);

##  Basic function is the general method.
InstallMethod(ReflectionSubgroup, 
              ["CanGeneratingReflections", "IsList"], CHEVIE_ReflectionSubgroupBasic);

##  A reflection subgroup of a reflection subgroup U is constructed as
##  reflection subgroup of the reflection parent of U. So, a reflection 
##  parent never has a reflection parent itself.
InstallMethod(ReflectionSubgroup, "delegate to reflection parent",
              ["CanGeneratingReflections and HasReflectionParent", "IsList"], 
              SUM_FLAGS,
function(U, l)
  local n, inc;
  n := NrGeneratingReflections(U);
  if ForAll(l, i-> IsPosInt(i) and i <= n) then
    # works also for infinite groups
    inc := GeneratingReflectionsInclusion(U);
  elif CanGeneratingRoots(U) then
    inc := RootsInclusion(U);
  else
    inc := ReflectionsInclusion(U);
  fi;
  return ReflectionSubgroup(ReflectionParent(U), inc{l});
end);

###########################################################################
##  
#F  ReflectionsInclusion( W )           [Oper]
#F  GeneratingReflectionsInclusion( W )           [Oper]
#F  ReflectionsRestriction( W )           [Oper]
##  
##  <#GAPDoc Label="ReflectionsInclusion">
##  <ManSection >
##  <Attr Arg="U" Name="ReflectionsInclusion" />
##  <Attr Arg="U" Name="GeneratingReflectionsInclusion" />
##  <Attr Arg="U" Name="ReflectionsRestriction" />
##  <Returns>lists of positions</Returns>
##  <Description>
##  
##  Let   <A>U</A>    be   a   reflection   subgroup    and   <C>W</C>   its
##  reflection  parent,  see  <Ref  Attr="ReflectionParent"/>.  Furthermore,
##  let  <C>reflU</C>   and  <C>reflW</C>   be  the  lists   of  reflections
##  <C>Reflections(<A>U</A>)</C>  and  <C>Reflections(W)</C>,  respectively.
##  <P/>
##  
##  Then    <C>ReflectionsInclusion(<A>U</A>)</C>    is   a    list    which
##  contains    in     position    <C>i</C>    the    position     of    the
##  <C>i</C>-th   element  of   <C>reflU</C>  in   the  list   <C>reflW</C>.
##  <C>GeneratingReflectionsInclusion(<A>U</A>)</C> is  just the  first part
##  of  the same  list which  corresponds to  the generating  reflections of
##  <A>U</A>. This is often sufficient to  know and works also when the list
##  of all reflections is very long or even infinite.<P/>
##  
##  The  list returned  by  <C>ReflectionsRestriction(U)</C>  is unbound  in
##  position  <C>i</C> if  the <C>i</C>-th  element of  <C>reflW</C> is  not
##  contained in <C>reflU</C>. Otherwise it is bound to the position of this
##  element in <C>reflU</C>.<P/>
##  
##  If  <A>U</A> has  no  reflection  parent then  <A>U</A>  itself is  used
##  instead.
##  
##  <Example>
##  gap> W := ReflectionGroup([(1,2), (2,3), (3,4)]);; Reflections(W);
##  [ (1,2), (2,3), (3,4), (1,3), (2,4), (1,4) ]
##  gap> U := ReflectionSubgroup(W, [2, 3]);; Reflections(U);
##  [ (2,3), (3,4), (2,4) ]
##  gap> ReflectionsInclusion(U);  
##  [ 2, 3, 5 ]
##  gap> GeneratingReflectionsInclusion(U);
##  [ 2, 3 ]
##  gap> ReflectionsRestriction(U);
##  [ , 1, 2,, 3 ]
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
##  avoid to compute all reflections if only generating ones are needed
InstallMethod(GeneratingReflectionsInclusion, ["HasReflectionParent"],
function(G)
  local   rp,  gen,  rpgen,  rpp;
  rp := ReflectionParent(G);
  gen := GeneratingReflections(G);
  rpgen := GeneratingReflections(rp);
  if IsSubset(rpgen, gen) then
    return List(gen, x-> Position(rpgen, x));
  else
    return ReflectionsInclusion(G){[1..NrGeneratingReflections(G)]};
  fi;
end);
# groups without parent are considered as their own parent
InstallMethod(GeneratingReflectionsInclusion, ["CanGeneratingReflections"],
G-> [1..NrGeneratingReflections(G)]  );

##  positions of all reflections in list of reflections of parent
InstallMethod(ReflectionsInclusion, ["HasReflectionParent"],
function(G)
  local   refs;
  refs := Reflections(ReflectionParent(G));
  return List(Reflections(G), r-> Position(refs, r));
end);
InstallMethod(ReflectionsInclusion, ["CanGeneratingReflections"],
G-> [1..Length(Reflections(G))]  );

##  positions of all reflections of parent in list of reflections
##  (position unbound if not in subgroup)
InstallMethod(ReflectionsRestriction, ["HasReflectionParent"],
function(G)
  local inc, res, i;
  inc := ReflectionsInclusion(G);
  res := [];
  for i in [1..Length(inc)] do
    res[inc[i]] := i;
  od;
  return res;
end);
InstallMethod(ReflectionsRestriction, ["CanGeneratingReflections"],
G-> ReflectionsInclusion(G));

##  generic `ReflectionSubgroup' by elements instead of positions:
InstallGlobalFunction(ReflectionSubgroupByElements,
function(G, l)
  local   lr,  ll;
  lr := GeneratingReflections(G);
  # first check is subset of generating reflections (G may be infinite)
  if IsSubset(lr, l) then
    ll := List(l, x-> Position(lr, x));
  else
    lr := Reflections(G);
    ll := List(l, x-> Position(lr, x));
  fi;
  return ReflectionSubgroup(G, ll);
end);

##  default for GeneratorsOfGroup is GeneratingReflections
InstallMethod(GeneratorsOfGroup, ["CanGeneratingReflections"],
       GeneratingReflections);
InstallMethod(GeneratorsOfGroup, 
       ["IsGroup and IsHandledByNiceMonomorphism and CanGeneratingReflections"],
       GeneratingReflections);
