############################################################################
##  
#W  GenRoot.gi           GAP package ReflectionGroups          Frank Lübeck
##  
##  The files prg/GenRoot.g{d,i} contain basic functions for roots, coroots,
##  reflections and  reflection groups  which have an  associated reflection
##  representation.
##  

#################  basics for reflection matrices ######################
##  
##  - coroot from root and order of reflection (arg[2] pos. integer)
##    coroot = (1-E(order)) / norm(root) * ComplConj(root)
##  - or the eigenvalue zeta is given as arg[2], then
##    coroot = (1-zeta) / norm(root) * ComplConj(root)
##  - or arg[2] = r/s is positive rational, this is interpreted as
##    zeta = E(s)^r
##  Above we need `ComplexConj(root)' since we don't interpret this
##  as argument for the standard scalar product but as element of the
##  dual space wrt. the dual basis.
##  
###########################################################################
##
##  <#GAPDoc Label="ReflectionEigenvalue">
##  <ManSection >
##  <Func Arg="a" Name="ReflectionEigenvalue" />
##  <Returns>a cyclotomic number or the argument <A>a</A></Returns>
##  <Description>
##  Several functions of this package accept the non-trivial eigenvalue 
##  <M>\zeta</M> of a reflection in the three forms described in <Ref 
##  Subsect="ss:SpecEigenValRefl"/>: as root of unity, as positive integer 
##  <M>n</M> standing for <C>E(</C><M>n</M><C>)</C>, or as positive 
##  rational number <M>r/s</M> (in lowest terms) standing for <M>\zeta = 
##  </M><C>E(</C><M>s</M><C>)^</C><M>r</M>. This function translates the 
##  second and third form into the first, any other argument <A>a</A> is 
##  returned unchanged.
##  <Example>
##  gap> ReflectionEigenvalue(1/2);
##  -1
##  gap> ReflectionEigenvalue(2/3);
##  E(3)^2
##  gap> ReflectionEigenvalue(4);
##  E(4)
##  gap> ReflectionEigenvalue(E(5));
##  E(5)
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
InstallGlobalFunction(ReflectionEigenvalue, function(a)
  if IsInt(a) and a>0 then
    return E(a);
  elif IsRat(a) and a>0 then
    return E(DenominatorRat(a))^NumeratorRat(a);
  else
    return a;
  fi;
end);

############################################################################
##  
##  <#GAPDoc Label="DistinguishedCoroot">
##  <Subsection Label="ss:DistRefl">
##  <Heading>Distinguished Reflections and Coroots</Heading>
##  The following  notion is  only needed for  complex reflections  of order
##  larger than two.<P/>
##  We  call  a  reflection <Emph>distinguished</Emph>  if  the  non-trivial
##  eigenvalue  is of  the  form  <C>E(d)</C> where  <C>d</C>  is the  order
##  of  the  reflection.   Let  a  reflection  <M>s</M>  be   defined  by  a
##  root  <M>r</M>  and coroot  <M>r^\vee</M>.  Then  we call  <M>r^\vee</M>
##  <Emph>distinguished</Emph>  (with respect  to <M>r</M>)  if <M>s</M>  is
##  distinguished.<P/>
##  There  is always  a unique  scalar  multiple of  <M>r^\vee</M> which  is
##  distinguished and  determines with <M>r</M> a  reflection that generates
##  the same cyclic group as <M>s</M>.
##  </Subsection>
##  
##  <ManSection >
##  <Heading>Computing Coroots</Heading>
##  <Oper Arg="root[, eigenvalue]" Name="Coroot" />
##  <Oper Arg="root, coroot" Name="DistinguishedCoroot" />
##  <Returns>coroot as vector</Returns>
##  <Description>
##  The optional argument <Arg>eigenvalue</Arg> can be specified in any of
##  the formats explained in <Ref Subsect="ss:SpecEigenValRefl" />. Its
##  default value is <C>-1</C>.<P/>
##  
##  The   first  operation   <Ref  Oper="Coroot"   />  returns   the  coroot
##  corresponding to the given <Arg>root</Arg> and <Arg>eigenvalue</Arg>, as
##  explained in <Ref Subsect="ss:ReflRootCoroot"  />.<P/>
##  
##  The operation <Ref Oper="DistinguishedCoroot" /> returns the multiple of
##  the  given <Arg>coroot</Arg>  which  is distinguished  and defines  with
##  <Arg>root</Arg> a reflection of the same  order (it is a primitive power
##  of the reflection defined by <Arg>root</Arg> and <Arg>coroot</Arg>).
##  
##  <Example> 
##  gap> r := [1, 1];   
##  [ 1, 1 ]
##  gap> Coroot(r);
##  [ 1, 1 ]
##  gap> cr := Coroot(r, 2/3);
##  [ -1/2*E(3)-E(3)^2, -1/2*E(3)-E(3)^2 ]
##  gap> dcr := DistinguishedCoroot(r, cr);
##  [ -E(3)-1/2*E(3)^2, -E(3)-1/2*E(3)^2 ]
##  gap> dcr = (1+E(3)^2) * cr;
##  true
##  </Example> 
##  </Description> 
##  </ManSection>
##  <#/GAPDoc>
##  
InstallMethod(Coroot, ["IsRowVector", "IsCyc"], function(root, a)
  local   conjroot, zeta;
  zeta := ReflectionEigenvalue(a);
  conjroot := ComplexConjugate(root);
  return (1-zeta)/ (root*conjroot) * conjroot;
end);
##  default order is two, resp. eigenvalue is -1
InstallMethod(Coroot, ["IsRowVector"], function(root)
  return Coroot(root, -1);
end);
InstallMethod(DistinguishedCoroot, ["IsRowVector", "IsRowVector"], 
function(root, coroot) 
  local zeta, want, c, ev;
  zeta := 1 - coroot*root;
  want := E(Order(zeta));
  if zeta = want then
    return coroot;
  fi;
  c := 1;
  ev := zeta;
  while ev <> want do
    ev := ev*zeta;
    c := 1 + c*zeta;
  od;
  return c * coroot;
end);
InstallMethod(DistinguishedCoroot, ["IsRowVector", "IsCyc"], function(root, a)
  local zeta;
  zeta := ReflectionEigenvalue(a);
  return Coroot(root, E(Order(zeta)));
end);

###########################################################################
##  
##  This is similar to `ReflectionMat' in library, but that is no operation.
##  
##  <#GAPDoc Label="ReflectionMatrix">
##  <ManSection >
##  <Oper Arg="root, coroot" Name="ReflectionMatrix" />
##  <Oper Arg="root[, eigenvalue]" Name="ReflectionMatrix" 
##        Label="with eigenvalue" />
##  <Returns>matrix for reflection</Returns>
##  <Description>
##  
##  In the first  form <A>root</A> and <A>coroot</A> must be  vectors over a
##  cyclotomic field of the same  dimension. While <A>root</A> is considered
##  as element  of a vector space  <M>V</M> with respect to  some basis, the
##  vector <A>coroot</A>  is considered  as element of  the dual  space with
##  respect to the dual basis. The operation returns the reflection  <M>s: V
##  \rightarrow V</M>,  <M>x \mapsto  x -  <A>coroot</A>(x) <A>root</A></M>,
##  see <Ref Subsect="ss:ReflRootCoroot"/> above for more details. It is not 
##  checked that the map is a reflection, i.e., has finite order (if in
##  doubt check <C>Order(1-<A>coroot</A>*<A>root</A>)</C>). The reflection
##  is returned as a matrix which acts from the right on elements of <M>V</M>. 
##  <P/>
##  
##  In the second form of the command the coroot is first computed with 
##  <C>Coroot(<A>root</A>[, <A>eigenvalue</A>])</C>,
##  see <Ref Oper="Coroot"/>.
##  
##  <Example>
##  gap> r := ReflectionMatrix([1,1,1],[0,0,1-E(3)]);
##  [ [ 1, 0, 0 ], [ 0, 1, 0 ], [ 2*E(3)+E(3)^2, 2*E(3)+E(3)^2, E(3) ] ]
##  gap> Order(r);
##  3
##  gap> r := ReflectionMatrix([0,1,1],3);
##  [ [ 1, 0, 0 ], [ 0, -1/2*E(3)^2, E(3)+1/2*E(3)^2 ], 
##    [ 0, E(3)+1/2*E(3)^2, -1/2*E(3)^2 ] ]
##  gap> r := ReflectionMatrix([1,1,0],2/3);         
##  [ [ -1/2*E(3), 1/2*E(3)+E(3)^2, 0 ], [ 1/2*E(3)+E(3)^2, -1/2*E(3), 0 ], 
##    [ 0, 0, 1 ] ]
##  gap> r := ReflectionMatrix([1,1,1]);             
##  [ [ 1/3, -2/3, -2/3 ], [ -2/3, 1/3, -2/3 ], [ -2/3, -2/3, 1/3 ] ]
##  gap> Order(r);
##  2
##  </Example>
##  </Description>
##  </ManSection>
##  
##  <#/GAPDoc>
##  
##  reflection from a root and coroot 
##  arg: root, coroot;  result: matrix for x-> x - (x*coroot) root 
##  root*coroot <> 0
InstallMethod(ReflectionMatrix, ["IsRowVector", "IsRowVector"], 
function(root, coroot)
  local   dim,  id;
  dim := Length(root);
  id := IdentityMat(dim);
  return List([1..dim], i-> id[i]-coroot[i]*root);
end);

InstallMethod(ReflectionMatrix, ["IsRowVector", "IsCyc"], function(root, a)
  return ReflectionMatrix(root, Coroot(root, a));
end);
##  default order is two (for vectors in Euclidean space with standard
##  scalar product)
InstallMethod(ReflectionMatrix, ["IsRowVector"], function(root)
  return ReflectionMatrix(root, Coroot(root, -1));
end);

###########################################################################
##  
##  <#GAPDoc Label="ReflectionGroupByRoots">
##  <ManSection >
##  <Func Arg="roots, coroots" Name="ReflectionGroupByRoots" />
##  <Func Arg="roots[, eigenvals]" Name="ReflectionGroupByRoots" 
##  Label="with eigenvalues"/>
##  <Returns>a reflection group as matrix group</Returns>
##  <Description>
##  
##  The arguments <A>roots</A> and <A>coroots</A> or <A>eigenvals</A>,
##  respectively, must be lists of the same lengths. Entries in the same
##  positions specify a root-coroot pair. Eigenvalues can be specified in
##  any format that is explained in <Ref Subsect="ss:SpecEigenValRefl" />.
##  If not given they are assumed as <M>-1</M>.
##  <P/>
##  
##  This  function   returns  the matrix group generated by the reflections
##  which are computed by <Ref Oper="ReflectionMatrix"/> for each
##  root-coroot pair.
##  <P/>
##  
##  <Example><![CDATA[
##  gap> # infinite dihedral group, generators have the same root
##  gap> rts := [[1,0],[1,0]];
##  [ [ 1, 0 ], [ 1, 0 ] ]
##  gap> crts := [[2,0],[2,1]];
##  [ [ 2, 0 ], [ 2, 1 ] ]
##  gap> g := ReflectionGroupByRoots(rts,crts);
##  <reflection group with 2 generating reflections>
##  gap> Size(g);
##  infinity
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
InstallGlobalFunction(ReflectionGroupByRoots, function(roots, arg...)
  local evorcr, coroots, gens, res, i;
  if Length(arg) > 0 then
    evorcr := arg[1];
  else
    evorcr := List(roots, a-> -1);
  fi;
  coroots := [];
  # compute coroot if only eigenvalue given
  for i in [1..Length(roots)] do
##  Should we better use distiguished coroots here?
##      if IsList(evorcr[i]) then
##        Add(coroots, DistinguishedCoroot(roots[i], evorcr[i]));
##      else
##        Add(coroots, Coroot(roots[i], E(Order(evorcr[i]))));
##      fi;
    # we take the roots and coroots as given
    if IsRowVector(evorcr[i]) then
      Add(coroots, evorcr[i]);
    else
      Add(coroots, Coroot(roots[i], evorcr[i]));
    fi;
  od;
  gens := List([1..Length(roots)], i-> ReflectionMatrix(roots[i], coroots[i]));
  if Length(gens) = 0 then
    res := ReflectionGroup(gens, [[1]]);
    Setter(LieRank)(res, 1);
  else
    res := ReflectionGroup(gens);
  fi;
  # see next attribute
  Setter(MatricesGeneratingReflections)(res, gens);
  Setter(GeneratingRoots)(res, roots);
  Setter(GeneratingCoroots)(res, coroots);

  # overwrite for printing
  res!.PrintNameAndArgs := ["ReflectionGroupByRoots", 
                            Concatenation([roots], arg)];

  return res;
end);

###########################################################################
##  
##  <#GAPDoc Label="MatricesGeneratingReflections">
##  
##  <ManSection >
##  <Attr Arg="W" Name="MatricesGeneratingReflections" />
##  <Returns>list of matrices</Returns>
##  <Description>
##  
##  This    attribute   returns    for    a   group    <A>W</A>   in    <Ref
##  Filt="CanGeneratingRoots"/>    the   list    of   reflection    matrices
##  corresponding to the generating roots  and coroots of <A>W</A>; see <Ref
##  Oper="ReflectionMatrix"/>.<P/>
##  
##  Note that these need not be the <C>GeneratingReflections(<A>W</A>)</C>.
##  
##  <Example>
##  gap> genrts := [[1,-1,0],[0,2,-1]];; gencrts := [[1,-1,0 ],[0,1,0]];;
##  gap> W := ReflectionGroupByRoots(genrts, gencrts);;
##  gap> MatricesGeneratingReflections(W);
##  [ [ [ 0, 1, 0 ], [ 1, 0, 0 ], [ 0, 0, 1 ] ], 
##    [ [ 1, 0, 0 ], [ 0, -1, 1 ], [ 0, 0, 1 ] ] ]
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
InstallMethod(MatricesGeneratingReflections, ["CanGeneratingRoots"], 
function(G)
  local   gr,  gcr;
  gr := GeneratingRoots(G);
  gcr := GeneratingCoroots(G);
  return List([1..Length(gr)], i-> ReflectionMatrix(gr[i], gcr[i]));
end);

###########################################################################
##  
##  <#GAPDoc Label="GeneratingRoots">
##  <ManSection >
##  <Heading>Getting generating roots and coroots</Heading>
##  <Attr Arg="W" Name="GeneratingRoots" />
##  <Returns>list of row vectors</Returns>
##  <Attr Arg="W" Name="GeneratingCoroots" />
##  <Returns>list of row vectors</Returns>
##  <Attr Arg="W" Name="NrGeneratingRoots" />
##  <Returns>a non-negative integer</Returns>
##  <Description>
##  
##  For   a  group   <A>W</A>   in   <Ref  Filt="CanGeneratingRoots"/>   the
##  attribute   <Ref  Attr="GeneratingRoots"/>   returns  a   list  of   row
##  vectors  over   the  cyclotomics.  This   is  interpreted  as   list  of
##  roots  in  a  complex  vector   space  <M>V</M>  with  respect  to  some
##  basis   (see  <Ref   Oper="ReflectionMatrix"/>).   The  attribute   <Ref
##  Attr="GeneratingCoroots"/> also returns  a list (of same  length) of row
##  vectors, which are  this time interpreted as elements of  the dual space
##  <M>V^\vee</M> with  respect to  the dual  basis. (From  the mathematical
##  point of view it  would be nicer to have column  vectors as coroots, but
##  these would be unpleasant to type  and have less efficient arithmetic in
##  &GAP;.) <P/>
##  
##  The  attribute <Ref  Attr="NrGeneratingRoots"/>  returns  the number  of
##  generating roots.<P/>
##  
##  If <A>W</A> has already stored  the generating roots and the eigenvalues
##  of the generating  reflections but no generating coroots,  then the dual
##  space <M>V^\vee</M> is identified with  <M>V</M> via the standard scalar
##  product. The generating coroots are  then computed (and they are unique)
##  such  that  the  corresponding  reflections leave  the  standard  scalar
##  product invariant, see&nbsp;<Ref Subsect="ss:ReflRootCoroot"/>.<P/>
##  
##  </Description>
##  </ManSection>
##  
##  <#/GAPDoc>
##  
##  if `GeneratingCoroots' not given, we take `Coroot' with eigenvalue of
##  reflection given in `EigenvaluesGeneratingReflections'
InstallMethod(GeneratingCoroots, ["CanGeneratingRoots"], 
function(G)
  local   gr,  gro;
  gr := GeneratingRoots(G);
  gro := EigenvaluesGeneratingReflections(G);
  return List([1..Length(gr)], i-> Coroot(gr[i], gro[i]));
end);

###########################################################################
##  
##  <#GAPDoc Label="EigenvaluesGeneratingReflections">
##  <ManSection >
##  <Attr Arg="W" Name="EigenvaluesGeneratingReflections" />
##  <Returns>list of eigenvalues</Returns>
##  <Description>
##  
##  For <A>W</A> in <Ref Filt="CanGeneratingRoots"/> this attribute
##  returns the list of non-trivial eigenvalues of the generating
##  reflections.  Recall that these eigenvalues are roots
##  of unity.<P/>
##  
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
##  if `EigenvaluesGeneratingReflections' and `GeneratingCoroots' not given
##  the eigenvalues are assumed as -1 
InstallMethod(EigenvaluesGeneratingReflections, ["CanGeneratingRoots"], 
function(G)
  return 0*[1..Length(GeneratingRoots(G))] - 1;
end);
##  else we can compute them
InstallMethod(EigenvaluesGeneratingReflections, 
        ["CanGeneratingRoots and HasGeneratingCoroots"],  
function(G)
  local gr, gcr;
  gr := GeneratingRoots(G);
  gcr := GeneratingCoroots(G);
  return List([1..Length(gr)], i-> 1 - gr[i]*gcr[i]);
end);

InstallMethod(NrGeneratingRoots, ["CanGeneratingRoots"], 
G -> Length(GeneratingRoots(G))  );

##  same as number of generating reflections
InstallMethod(NrGeneratingReflections, ["CanGeneratingRoots"],
G -> NrGeneratingRoots(G)  );

###########################################################################
##  
##  <#GAPDoc Label="CartanMatrixAttr">
##  <ManSection >
##  <Attr Arg="W" Name="CartanMatrix" Label="as attribute" />
##  <Returns>a matrix</Returns>
##  <Description>
##  
##  The  group <A>W</A>  must be  in <Ref  Filt="CanGeneratingRoots"/>. This
##  attribute returns  a  square  matrix  <C>C</C> of  size  the  number  of
##  generating  roots   where  the  entry  <C>i,j</C>   is  the  <C>i</C>-th
##  generating coroot evaluated at the <C>j</C>-th generating root.
##  <P/>
##  Note that  the matrix <C>C</C> determines  the reflection representation
##  of <A>W</A> up to isomorphism if  the generating roots together with the
##  intersection of  all kernels  of the generating  coroots span  the whole
##  vector space <M>V</M>.
##  <P/>
##  Also note  that in  general this matrix  is not a  Cartan matrix  in the
##  sense of the  filter <Ref Oper="IsCartanMatrix"/> which  will be defined
##  in the next chapter.
##  <Example><![CDATA[
##  gap> rts := [[1,-1,0],[0,1,-1]];; # roots and coroots of GL3(K)
##  gap> W := ReflectionGroupByRoots(rts, rts);
##  <reflection group with 2 generating reflections>
##  gap> CartanMatrix(W);                                              
##  [ [ 2, -1 ], [ -1, 2 ] ]
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
# here we install the attribute for CanGeneratingRoots, the function
# CartanMatrix will call this attribute
InstallMethod(CartanMatrix, ["CanGeneratingRoots"],
G -> GeneratingCoroots(G) * TransposedMat(GeneratingRoots(G))  );

################  computing roots, coroots, permutations ############

###########################################################################
##  
##  <#GAPDoc Label="AllRoots">
##  <ManSection >
##  <Heading>Roots and Coroots</Heading>
##  <Attr Arg="W" Name="Roots" />
##  <Attr Arg="W" Name="Coroots" />
##  <Returns>a list of vectors</Returns>
##  <Attr Arg="W" Name="Reflections" Label="for CanGeneratingRoots" />
##  <Returns>a list of group elements</Returns>
##  <Description>
##  The  group   <A>W</A>  must  be  in   <Ref  Filt="CanGeneratingRoots"/>.
##  Then   <Ref   Attr="Roots"   />   returns  the   list   of   all   roots
##  starting  with  the   generating  roots.  This  is  the   union  of  the
##  orbits   of   the   generating   roots   under   the   group   generated
##  by  <C>MatricesGeneratingReflections(<A>W</A>)</C>.   The  corresponding
##  coroots  in the  same  order  are returned  by  <Ref Attr="Coroots"  />.
##  <P/>
##  For  groups  in  <Ref  Filt="CanGeneratingRoots"/>  the  attribute  <Ref
##  Attr="Reflections" /> returns  the reflections in the same  order as the
##  roots and coroots.
##  <Example>
##  gap> genrts := [[1,-1,0],[0,2,-1]];; gencrts := [[1,-1,0 ],[0,1,0]];;
##  gap> W := ReflectionGroupByRoots(genrts, gencrts);;
##  gap> Roots(W);
##  [ [ 1, -1, 0 ], [ 0, 2, -1 ], [ -1, 1, 0 ], [ 1, 1, -1 ], [ 2, 0, -1 ], 
##    [ 0, -2, 1 ], [ -1, -1, 1 ], [ -2, 0, 1 ] ]
##  gap> Coroots(W);
##  [ [ 1, -1, 0 ], [ 0, 1, 0 ], [ -1, 1, 0 ], [ 1, 1, 0 ], [ 1, 0, 0 ], 
##    [ 0, -1, 0 ], [ -1, -1, 0 ], [ -1, 0, 0 ] ]
##  gap> Reflections(W)[5] = ReflectionMatrix(Roots(W)[5], Coroots(W)[5]);
##  true
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  all `Roots' by orbit algorithm
InstallMethod(Roots, ["CanGeneratingRoots"],
# we compute the roots together with the coroots
# by operating on pairs [root,coroot]
function(G)
  local rts, crts, rcr, orb;
  rts := GeneratingRoots(G);
  crts := GeneratingCoroots(G);
  rcr := List([1..Length(rts)], i-> [rts[i], crts[i]]);
  orb := FullOrbits(MatricesGeneratingReflections(G), rcr,
           function(v, g) return [v[1]*g, v[2]*TransposedMat(g^-1)]; end);
  crts := List(orb, a-> a[2]);
  Setter(Coroots)(G, crts);
  return List(orb, a-> a[1]);
end);

###########################################################################
##  
##  <#GAPDoc Label="PositionRoot">
##  <ManSection >
##  <Oper Arg="W, r" Name="PositionRoot" />
##  <Attr Arg="W" Name="RootOrbitRepresentatives" />
##  <Returns>an integer or <K>fail</K>, a list of integers</Returns>
##  <Description>
##  The  group   <A>W</A>  must  be  in   <Ref  Filt="CanGeneratingRoots"/>
##  with a finite list of roots. <Ref Oper="PositionRoot"/> returns the 
##  position of the vector <A>r</A> in <C>Roots(<A>W</A>)</C> (using a 
##  sorted copy of the list of roots), or <K>fail</K> if <A>r</A> is not a
##  root. <P/>
##  
##  <Ref Attr="RootOrbitRepresentatives"/> returns a list which has at 
##  position <C>i</C> the position of the first root in the 
##  <A>W</A>-orbit of the <C>i</C>-th root. (These are positions of 
##  generating roots.)
##  <Example>
##  gap> g2 := ReflectionGroupByRoots([ [ 1, -1, 0 ], [ -2, 1, 1 ] ]);;
##  gap> PositionRoot(g2, [1,1,-2]); PositionRoot(g2, [1,1,1]);
##  12
##  fail
##  gap> RootOrbitRepresentatives(g2);
##  [ 1, 2, 1, 1, 2, 2, 1, 1, 2, 2, 1, 2 ]
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
# to find position of given root quickly
InstallMethod(CHEVIE_SortedRoots, ["CanGeneratingRoots"], function(W)
  local r, p;
  r := ShallowCopy(Roots(W));
  p := [1..Length(r)];
  SortParallel(r, p);
  MakeImmutable(r);
  IsSet(r);
  return [r, p];
end);
InstallMethod(PositionRoot, ["CanGeneratingRoots", "IsObject"],
function(W, r)
  local sr, p;
  sr := CHEVIE_SortedRoots(W);
  p := Position(sr[1], r);
  if p = fail then
    return fail;
  else
    return sr[2][p];
  fi;
end);


###########################################################################
##  
##  <#GAPDoc Label="PermsRoots">
##  <ManSection >
##  <Attr Arg="W" Name="PermsRoots" />
##  <Returns>a list of permutations</Returns>
##  <Description>
##  The  group   <A>W</A>  must  be  in   <Ref
##  Filt="CanGeneratingRoots"/>, the generating roots must be linearly
##  independent (see <Ref Prop="IsBasisGeneratingRoots"/>),
##  and    <C>Roots(<A>W</A>)</C>     must    be    finite.     Then    <Ref
##  Attr="PermsRoots"   />  returns   the  permutations   induced  by   the
##  matrices <C>MatricesGeneratingReflections(<A>W</A>)</C> (see <Ref 
##  Attr="MatricesGeneratingReflections"/>) on the roots
##  (identified by their position in <C>Roots(<A>W</A>)</C>).
##  
##  <Example>
##  gap> genrts := [[1,-1,0],[0,2,-1]];; gencrts := [[1,-1,0 ],[0,1,0]];;
##  gap> W := ReflectionGroupByRoots(genrts, gencrts);;
##  gap> PermsRoots(W);
##  [ (1,3)(2,5)(6,8), (1,4)(2,6)(3,7) ]
##  gap> U := ReflectionSubgroup(W, [2]);;
##  gap> Roots(U);
##  [ [ 0, 2, -1 ], [ 0, -2, 1 ] ]
##  gap> PermsRoots(U);
##  [ (1,2) ]
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
InstallMethod(PermsRoots, ["CanGeneratingRoots"],
function(G)
  local   rts, pp, mats;
  if not IsBasisGeneratingRoots(G) then
    Error("PermsRoots: generating roots must be linearly independent.");
  fi;
  rts := ShallowCopy(Roots(G));
  pp := Sortex(rts)^-1;
  mats := MatricesGeneratingReflections(G);
  return List(mats, m-> (Sortex(rts * m)^-1)^pp);
end);

##  this is an attribute just for caching purposes
InstallMethod(CHEVIE_OrbitsAndWordsPermsCGR, ["CanGeneratingRoots"],
function(G)
  return OrbitsAndWordsPerms(PermsRoots(G), RootsInclusion(G), []);
end);

InstallMethod(RootOrbitRepresentatives, ["CanGeneratingRoots"],
        function(G)
  local   res,  ow,  orb,  i,  a;
  res := [];
  ow := CHEVIE_OrbitsAndWordsPermsCGR(G);
  for orb in ow do
    i := orb[1][1];
    for a in orb do
      res[a[1]] := i;
    od;
  od;
  return res;
end);

##  all `Coroots' in same order as `Roots'
InstallMethod(Coroots, ["CanGeneratingRoots"],
function(G)
  local mats, res, orb, a;
  if not HasRoots(G) then
    # the method for Roots computes and sets the coroots as well
    Roots(G);
    if HasCoroots(G) then
      return Coroots(G);
    fi;
  fi;
  # the roots are known (maybe set explicitly), we transport the
  # generating coroots along the orbits of the roots
  mats := List(MatricesGeneratingReflections(G), m-> TransposedMat(m^-1));
  res := [];
  res{[1..NrGeneratingRoots(G)]} := GeneratingCoroots(G);
  for orb in OrbitsAndWordsPerms(PermsRoots(G), [1..Length(Roots(G))],
                                 [1..NrGeneratingRoots(G)]) do
    for a in orb do
      if a[2] <> 0 then
        res[a[1]] := res[a[3]] * mats[a[2]];
      fi;
    od;
  od;
  return res;
end);

##  default method for `GeneratingReflections' returns matrices
InstallMethod(GeneratingReflections, ["CanGeneratingRoots"], 
        MatricesGeneratingReflections);

##  we overwrite `Reflections' by a more efficient function which also
##  guarantees that they are now in bijection with (and ordered as)
##  the `Roots'
##  (we use an extra function which can be applied to different sets
##  of generators)
InstallMethod(Reflections, ["CanGeneratingRoots"],
function(G)
  local   ow,  go,  pgr,  res,  orb,  i,  a,  g;
  ow := CHEVIE_OrbitsAndWordsPermsCGR(G);
  go := OrdersGeneratingReflections(G);
  res := ShallowCopy(GeneratingReflections(G));
  for orb in ow do
    for i in [2..Length(orb)] do
      a := orb[i];
      g := res[a[2]];
      # this is    res[a[3]] ^ g
      res[a[1]] := g^(go[a[2]]-1) * res[a[3]] * g;
    od;
  od;
  return res;
end);
  
###########################################################################
##  
##  <#GAPDoc Label="IndependentRoots">
##  <ManSection >
##  <Attr Arg="W" Name="IndependentRoots" />
##  <Returns>list of positions</Returns>
##  <Description>
##  
##  For a group <A>W</A>  in <Ref Filt="CanGeneratingRoots"/> this attribute
##  returns a  list of positions  of generating  roots which form  a maximal
##  linearly independent subset of all generating roots.
##  
##  <Example><![CDATA[
##  gap> W := ReflectionGroupByRoots([[1,-1,0],[-1,1,0],[0,1,-1]]);
##  <reflection group with 3 generating reflections>
##  gap> IndependentRoots(W);       
##  [ 1, 3 ]
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
InstallMethod(IndependentRoots, ["CanGeneratingRoots"], 
        function(G)
  return LinearlyIndependentRows(GeneratingRoots(G));
end);

###########################################################################
##  
##  <#GAPDoc Label="BaseExtensionRoots">
##  <ManSection >
##  <Attr Arg="W" Name="BaseExtensionRoots" />
##  <Returns><C>[</C>list of basis vectors, 
##  right inverse matrix<C>]</C></Returns>
##  <Description>
##  
##  The  group <A>W</A>  must be  in <Ref  Filt="CanGeneratingRoots"/>. This
##  attribute returns a list with two entries.  The first is a list of basis
##  vectors of the space orthogonal to all coroots of <A>W</A>, that is, the
##  intersection of the  null spaces of all coroots.  Considering this first
##  entry  as a  matrix, the  second entry  is its  right inverse,  see <Ref
##  Func="RightInverseMatrix"/>.
##  
##  <Example><![CDATA[
##  gap> W := ReflectionGroupByRoots([[1,-1,0],[-1,1,0],[0,1,-1]]);
##  <reflection group with 3 generating reflections>
##  gap> BaseExtensionRoots(W);
##  [ [ [ 1, 1, 1 ] ], [ [ 1 ], [ 0 ], [ 0 ] ] ]
##  gap> List(GeneratingCoroots(W), cr-> BaseExtensionRoots(W)[1] * cr); 
##  [ [ 0 ], [ 0 ], [ 0 ] ]
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
InstallMethod(BaseExtensionRoots, ["CanGeneratingRoots"],
function(G)
  local ir, sp;
  if LieRank(G) - SemisimpleRank(G) = 0 then
    return [[],[]];
  fi;
  if SemisimpleRank(G) = 0 then
    return [IdentityMat(LieRank(G)), IdentityMat(LieRank(G))];
  fi;
  sp := NullspaceMat(TransposedMat(GeneratingCoroots(G)));
  return [sp, RightInverseMatrix(sp)];
end);

################  reflection subgroups with roots ##################

##  transfer the roots to a reflection subgroup, here l is list of positions
##  in list of reflections
InstallMethod(ReflectionSubgroup, ["CanGeneratingRoots", "IsList"],
        function(G, l)
  local   res,  pos;
  res := CHEVIE_ReflectionSubgroupBasic(G, l);
  l := GeneratingReflectionsInclusion(res);
  SetGeneratingRootsInclusion(res, l);
  if not IsSubset([1..NrGeneratingRoots(G)], l) then
    # non parabolic, in particular G is finite
    SetGeneratingRoots(res, Roots(G){l});
    SetGeneratingCoroots(res, Coroots(G){l});
  else
    SetGeneratingRoots(res, GeneratingRoots(G){l});
    SetGeneratingCoroots(res, GeneratingCoroots(G){l});
  fi;
  return res;
end);

        
###########################################################################
##  
##  <#GAPDoc Label="RootsInclusion">
##  <ManSection >
##  <Attr Arg="U" Name="RootsInclusion" />
##  <Attr Arg="U" Name="GeneratingRootsInclusion" />
##  <Attr Arg="U" Name="RootsRestriction" />
##  <Returns>lists of positions</Returns>
##  <Description>
##  
##  Let   <A>U</A>  be   a  reflection   subgroup  with   reflection  parent
##  <C>W</C> which is in  <Ref Filt="CanGeneratingRoots"/>.  Let <C>rtsU</C>
##  and  <C>rtsW</C>  be  the  lists  of  roots  <C>Roots(<A>U</A>)</C>  and
##  <C>Roots(W)</C>, respectively.
##  <P/>
##  
##  Then  <C>RootsInclusion(<A>U</A>)</C>  is  a   list  which  contains  in
##  position <C>i</C> the position of the <C>i</C>-th element of <C>rtsU</C>
##  in  the list  <C>rtsW</C>. <C>GeneratingRootsInclusion(<A>U</A>)</C>  is
##  just the first part of the same list which corresponds to the generating
##  roots of <A>U</A>. This is often  sufficient to know and works also when
##  the list of all roots is very long or even infinite.<P/>
##  
##  The list  returned by <C>RootsRestriction(U)</C> is  unbound in position
##  <C>i</C> if the  <C>i</C>-th element of <C>rtsW</C> is  not contained in
##  <C>rtsU</C>. Otherwise  it is bound to  the position of this  element in
##  <C>rtsU</C>.<P/>
##  
##  If  <A>U</A> has  no  reflection  parent then  <A>U</A>  itself is  used
##  instead.
##  
##  <Example><![CDATA[
##  gap> W := ReflectionGroupByRoots([[1,-1,0],[-1,1,0],[0,1,-1]]);;
##  gap> Roots(W);
##  [ [ 1, -1, 0 ], [ -1, 1, 0 ], [ 0, 1, -1 ], [ 1, 0, -1 ], [ -1, 0, 1 ], 
##    [ 0, -1, 1 ] ]
##  gap> U := ReflectionSubgroup(W, [3]);;
##  gap> Roots(U);
##  [ [ 0, 1, -1 ], [ 0, -1, 1 ] ]
##  gap> RootsInclusion(U);
##  [ 3, 6 ]
##  gap> GeneratingRootsInclusion(U);
##  [ 3 ]
##  gap> RootsRestriction(U);
##  [ ,, 1,,, 2 ]
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
##  `RootsInclusion' and `RootsRestriction'. Here `ReflectionsInclusion' and
##  `ReflectionsRestriction' are reduced to the functions for the roots.
##  Functions for `Roots' and similar are reduced to RootsInclusion and
##  RootsRestriction. So, the actual work is done here.
InstallMethod(RootsInclusion, ["CanGeneratingRoots"],
G-> [1..Length(Roots(G))] );
InstallMethod(RootsInclusion, ["CanGeneratingRoots and HasReflectionParent"],
function(G)
  local sr;
  sr := CHEVIE_SortedRoots(ReflectionParent(G));
  return sr[2]{List(Roots(G), x-> PositionSorted(sr[1], x))};
end);

InstallMethod(RootsRestriction, ["CanGeneratingRoots"],
function(G)
  local   ri,  res,  i;
  ri := RootsInclusion(G);
  res := [];
  for i in [1..Length(ri)] do
    res[ri[i]] := i;
  od;
  return res;
end);

InstallMethod(ReflectionsInclusion, ["CanGeneratingRoots"], RootsInclusion);
InstallMethod(ReflectionsRestriction, ["CanGeneratingRoots"], RootsRestriction);

##### some functions for reflection subgroups by reduction to parent #########

InstallMethod(Roots, ["HasReflectionParent and HasRootsInclusion"],
G-> Roots(ReflectionParent(G)){RootsInclusion(G)} );
InstallMethod(Coroots, ["HasReflectionParent and HasRootsInclusion"],
G-> Coroots(ReflectionParent(G)){RootsInclusion(G)} );
InstallMethod(Reflections, ["HasReflectionParent and HasRootsInclusion"],
G-> Reflections(ReflectionParent(G)){RootsInclusion(G)} );
InstallMethod(GeneratingRoots, ["HasReflectionParent and \
               HasGeneratingReflectionsInclusion and CanGeneratingRoots"], 
G-> Roots(ReflectionParent(G)){GeneratingReflectionsInclusion(G)} );
InstallMethod(GeneratingRoots, 
        ["HasReflectionParent and HasRootsInclusion"], 
function(G)
  local rp, ri;
  rp := ReflectionParent(G);
  ri := RootsInclusion(G){[1..NrGeneratingReflections(G)]};
  if IsSubset([1..NrGeneratingRoots(rp)], ri) then
    return GeneratingRoots(rp){ri};
  else
    return Roots(rp){ri};
  fi;
end);
InstallMethod(GeneratingCoroots, 
        ["HasReflectionParent and HasRootsInclusion"], 
function(G)
  local rp, ri;
  rp := ReflectionParent(G);
  ri := RootsInclusion(G){[1..NrGeneratingReflections(G)]};
  if IsSubset([1..NrGeneratingRoots(rp)], ri) then
    return GeneratingCoroots(rp){ri};
  else
    return Coroots(rp){ri};
  fi;
end);

###########################################################################
##  
##  <#GAPDoc Label="IsBasisGeneratingRoots">
##  <ManSection >
##  <Prop Arg="W" Name="IsBasisGeneratingRoots" />
##  <Returns><K>true</K> or <K>false</K></Returns>
##  <Description>
##  For a group <A>W</A> in <Ref Filt="CanGeneratingRoots"/> this property
##  says if the generating roots of <A>W</A> are a basis of the vector space
##  spanned by all roots of <A>W</A>. Since each reflection 
##  <M>s</M> with root <M>r</M> maps a vector <M>v</M> to <M>v - 
##  r^\vee(v) r</M>, all roots are linear combinations of the generating 
##  roots, so this property means that the generating roots are linearly
##  independent. It is always <K>true</K> for groups in <Ref
##  Filt="CanSimpleRoots"/>.
##  <Example><![CDATA[
##  gap> W := ReflectionGroupByRoots([[1,-1,0],[0,1,-1]]);;
##  gap> IsBasisGeneratingRoots(W);
##  true
##  gap> W := ReflectionGroupByRoots([[1,-1,0],[0,1,-1],[1,0,-1]]);;
##  gap> IsBasisGeneratingRoots(W);
##  false
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
InstallMethod(IsBasisGeneratingRoots, ["CanGeneratingRoots"], 
function(W)
  local gr;
  gr := GeneratingRoots(W);
  return Length(gr) = 0 or RankMat(gr) = Length(gr);
end);

###########################################################################
##  
##  <#GAPDoc Label="RootsBySimples">
##  <ManSection >
##  <Attr Arg="W" Name="RootsBySimples" />
##  <Returns>a list of vectors</Returns>
##  <Description>
##  The  group   <A>W</A>  must  be  in   <Ref  Filt="CanGeneratingRoots"/>.
##  If its generating roots are a basis of the span of all roots (see <Ref
##  Prop="IsBasisGeneratingRoots"/>) this attribute returns the list of 
##  coefficient vectors of the roots <C>Roots(<A>W</A>)</C> with respect to
##  this basis, otherwise it returns <K>fail</K>. <P/>
##  
##  <Example>
##  gap> genrts := [[1,-1,0],[0,2,-1]];; gencrts := [[1,-1,0 ],[0,1,0]];;
##  gap> W := ReflectionGroupByRoots(genrts, gencrts);;
##  gap> RootsBySimples(W){[1..5]};
##  [ [ 1, 0 ], [ 0, 1 ], [ -1, 0 ], [ 1, 1 ], [ 2, 1 ] ]
##  gap> RootsBySimples(W) * GeneratingRoots(W) = Roots(W);
##  true
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
InstallMethod(RootsBySimples, ["CanGeneratingRoots"],
function(G)
  local gr, ri;
  gr := GeneratingRoots(G);
  if Length(gr) = 0 then
    return [];
  fi;
  if not IsBasisGeneratingRoots(G) then
    return fail;
  fi;
  return Roots(G) * RightInverseMatrix(gr);
end);

###########################################################################
##  
##  <#GAPDoc Label="LieRanks">
##  <ManSection >
##  <Heading>Ranks of Groups with Generating Roots</Heading>
##  <Attr Arg="W" Name="LieRank" />
##  <Attr Arg="W" Name="SemisimpleRank" />
##  <Returns>an integer</Returns>
##  <Description>
##  <Index>Lie rank</Index>
##  <Index >semisimple rank</Index>
##  
##  The  group <A>W</A>  must  be in  <Ref Filt="CanGeneratingRoots"/>.  The
##  attribute <Ref  Attr="LieRank"/> is  the dimension  of the  vector space
##  containing the roots. The  attribute <Ref Attr="SemisimpleRank"/> is the
##  dimension of the vector space spanned by the (generating) roots.
##  <P/>
##  Note that  in general  the dimensions  of the  spans of  the generating 
##  roots and of the generating coroots can be different.<P/>
##  
##  The names of these attributes come from the special case that the 
##  roots and coroots form the root datum of a connected reductive group;
##  then these numbers are the rank of the group and the rank of its 
##  derived subgroup.
##  
##  <Example><![CDATA[
##  gap> rts := [[1,-1,0],[0,1,-1]];; # roots and coroots of GL3(K)
##  gap> W := ReflectionGroupByRoots(rts, rts);
##  <reflection group with 2 generating reflections>
##  gap> LieRank(W);                                              
##  3
##  gap> SemisimpleRank(W);
##  2
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
InstallMethod(SemisimpleRank, ["CanGeneratingRoots"],
function(G)
  local gr;
  gr := GeneratingRoots(G);
  if Length(gr) = 0 then
    return 0;
  else
    return RankMat(GeneratingRoots(G));
  fi;
end);

##  `LieRank' is the dimension of the space containing the roots
InstallMethod(LieRank, ["CanGeneratingRoots"], 
function(G)
  local   rts;
  rts := GeneratingRoots(G);
  if Length(rts) = 0 then
    if HasReflectionParent(G) then
      return LieRank(ReflectionParent(G));
    fi;
    Error("Don't have roots. Please, tell me my Lie rank!\n");
  fi;
  return Length(rts[1]);
end);
