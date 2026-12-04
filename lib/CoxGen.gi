############################################################################
##  
#W  CoxGen.gi            GAP package ReflectionGroups          Frank Lübeck
##  
##  The files lib/CoxGen.g{d,i} contain basic functions  for Cartan
##  matrices, Coxeter matrices and general Coxeter groups.
##  

###########################################################################
##  
##  <#GAPDoc Label="CanCoxeterGenerators">
##  <ManSection >
##  <Filt Name="CanCoxeterGenerators" Arg="W" Type="category"/>
##  <Returns><K>true</K> or <K>false</K></Returns>
##  <Attr Arg="W" Name="CoxeterGenerators" />
##  <Returns>list of group elements</Returns>
##  <Description>
##  <Ref Filt="CanCoxeterGenerators" /> is a basic filter in the 
##  &ReflectionGroups; package.  It returns  whether  for the  given group  <A>W</A>  a list  of
##  Coxeter generators can be computed (in particular, <A>W</A> is a Coxeter
##  group  in this  case).  If <K>true</K>,  this list  is  returned by  the
##  attribute <Ref Attr="CoxeterGenerators"/>.
##  <P/>
##  Setting the attribute <Ref Attr="CoxeterGenerators"/> for a group
##  implies <Ref Filt="CanCoxeterGenerators"/> (but it is not checked 
##  that the given elements are Coxeter generators).
##  <Example>
##  gap> G := Group((1,2)(5,6), (2,3)(4,5), (3,4));;  # W(B3), signed permutations
##  gap> CanCoxeterGenerators(G);
##  false
##  gap> SetCoxeterGenerators(G, GeneratorsOfGroup(G));
##  gap> CanCoxeterGenerators(G);
##  true
##  gap> CoxeterMatrix(G);
##  [ [ 1, 3, 2 ], [ 3, 1, 4 ], [ 2, 4, 1 ] ]
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>


###########################################################################
##  
##  <#GAPDoc Label="IsCoxeterMatrix">
##  <ManSection >
##  <Func Arg="mat" Name="IsCoxeterMatrix" />
##  <Returns><K>true</K> or <K>false</K></Returns>
##  <Description>
##  This function  checks whether  the given matrix  <A>mat</A> is  a Coxeter
##  matrix as explained in <Ref Sect="sec:CoxGrpCartanMat" />.
##  <Example>
##  gap> IsCoxeterMatrix([[1,3],[2,1]]);
##  false
##  gap> IsCoxeterMatrix([[1,3],[3,1]]);
##  true
##  </Example>
##  </Description>
##  </ManSection>
##  
##  <ManSection >
##  <Attr Arg="W" Name="CoxeterMatrix" />
##  <Returns>a matrix in <Ref Filt="IsCoxeterMatrix"/></Returns>
##  <Description>
##  This attribute returns a Coxeter matrix  that is associated to an object
##  <A>W</A> (e.g., a group in <Ref Filt="CanCoxeterGenerators"/>).
##  <Example>
##  gap> CoxeterMatrix(CoxeterGroup([[2,0,-1],[0,2,-1],[-1,-1,2]]));
##  [ [ 1, 2, 3 ], [ 2, 1, 3 ], [ 3, 3, 1 ] ]
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
InstallGlobalFunction(IsCoxeterMatrix, function(mat)
  local d, i, j;
  if not IsMatrix(mat) then
    return false;
  fi;
  d := DimensionsMat(mat);
  if not d[1] = d[2] then
    return false;
  fi;
  if not ForAll([1..d[1]], i-> mat[i][i] = 1) then
    return false;
  fi;
  for i in [1..d[1]-1] do
    for j in [i+1..d[1]] do
      if mat[i][j] <> mat[j][i] or not IsInt(mat[i][j]) or mat[i][j] < 0 then
        return false;
      fi;
      if mat[i][j] = 1 then
        return false;
      fi;
    od;
  od;
  return true;
end);
InstallMethod(CoxeterMatrix, ["CanCoxeterGenerators"],
function( W )
  local   gen,  mat,  i,  j,  x,  ord;
  gen := CoxeterGenerators(W);
  mat := IdentityMat(Length(gen));
  for i in [1..Length(gen)] do
    for j in [1..i-1] do
      x := gen[i]*gen[j];
      ord := Order(x);
      mat[i][j] := ord;
      mat[j][i] := ord;
    od;
  od;
  
  return mat;
end);

###########################################################################
##  
##  <#GAPDoc Label="IsCartanMatrix">
##  <ManSection >
##  <Func Arg="mat" Name="IsCartanMatrix" />
##  <Returns><K>true</K> or <K>false</K></Returns>
##  <Description>
##  This function  checks whether  the given matrix   <A>mat</A> is  a Cartan
##  matrix as explained in <Ref Sect="sec:CoxGrpCartanMat" />.
##  <Example>
##  gap> IsCartanMatrix([[2,-(E(7)+E(7)^6)],[-2,1]]);
##  false
##  gap> IsCartanMatrix([[2,-3],[-1,2]]);
##  true
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
InstallGlobalFunction(IsCartanMatrix, function(mat)
  local c, cond, cc, i, j;
  if Length(mat) = 0 then
    return true;
  fi;
  if not Length(mat) = Length(mat[1]) then
    return false;
  fi;
  for i in [1..Length(mat)] do
    if mat[i][i] <> 2 then
      return false;
    fi;
  od;
  for i in [1..Length(mat)-1] do
    for j in [i+1..Length(mat)] do
      if mat[i][j] = 0 then
        if mat[j][i] <> 0 then
          return false;
        fi;
      else
        if mat[j][i] = 0 then
          return false;
        else
          if ComplexConjugate(mat[i][j]) <> mat[i][j] or
             ComplexConjugate(mat[j][i]) <> mat[j][i] then
            return false;
          fi;
          if HasPositiveRealPartCyc(mat[i][j]) or
             HasPositiveRealPartCyc(mat[j][i]) then
            return false;
          fi;
          c := mat[i][j]*mat[j][i];
          if not c in [1,2,(3+ER(5))/2, 3, 2+ER(2), 4] then
            cond := Conductor(c);
            cc := [(E(2*cond)+E(2*cond)^-1)/2, (E(4*cond)+E(4*cond)^-1)/2];
            if c <> 4*cc[1]^2 and c <> 4*cc[2]^2 then
              return false;
            fi;
          fi;
        fi;
      fi;
    od;
  od;
  return true;
end);

###########################################################################
##  
##  <#GAPDoc Label="CartanMatrixCoxeterMatrix">
##  <ManSection >
##  <Func Arg="coxmat[, sym]" Name="CartanMatrixCoxeterMatrix" />
##  <Returns>a Cartan matrix</Returns>
##  <Description>
##  This function returns a Cartan matrix corresponding to the given Coxeter
##  matrix <A>coxmat</A>. This is not  unique. By default this function will
##  use  integer entries  in  the  result where  possible.  If the  optional
##  argument  <A>sym</A> is  given, then  the (unique)  symmetric matrix  is
##  returned.
##  <Example>
##  gap> CartanMatrixCoxeterMatrix([[1,3],[3,1]]);
##  [ [ 2, -1 ], [ -1, 2 ] ]
##  gap> CartanMatrixCoxeterMatrix([[1,4],[4,1]]);
##  [ [ 2, -1 ], [ -2, 2 ] ]
##  gap> CartanMatrixCoxeterMatrix([[1,4],[4,1]], "sym");
##  [ [ 2, -E(8)+E(8)^3 ], [ -E(8)+E(8)^3, 2 ] ]
##  gap> (-E(8)+E(8)^3 )^2;
##  2
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
InstallGlobalFunction(CartanMatrixCoxeterMatrix,
function(coxm, sym...)
  local   rank,  cm,  cryst,  s,  t,  mst,  pos,  cos, RealPart;
  RealPart := function(x)
    return (x + GaloisCyc(x, -1))/2;
  end;

  rank := Length(coxm);
  cm := 2*IdentityMat(rank);
  cryst := [-1, -2, -3];
  for s in [1..rank] do
    for t in [1..s-1] do
      mst := coxm[s][t];
      pos := Position([3,4,6], mst);
      if IsInt(pos) and Length(sym) = 0 then
        # integral entries
        cm[s][t] := cryst[pos];
        cm[t][s] := -1;
      else
        # general case
        if mst = 0 then
          # infinite order
          cos := -2;
        elif IsInt(mst) and mst>1 then
          cos := -2 * RealPart(E(2*mst));
        else
          Error("Entry ",mst," not allowed in Coxeter matrix.\n");
        fi;
        cm[s][t] := cos;
        cm[t][s] := cos;
      fi;
    od;
  od;
  return cm;
end);

###########################################################################
##  
##  <#GAPDoc Label="CoxeterMatrixCartanMatrix">
##  <ManSection >
##  <Func Arg="cartmat" Name="CoxeterMatrixCartanMatrix" />
##  <Returns>a Coxeter matrix</Returns>
##  <Description>
##  This  function returns  the Coxeter  matrix corresponding  to the  given
##  Cartan matrix <A>cartmat</A>.
##  <Example>
##  gap> CoxeterMatrixCartanMatrix([ [ 2, -1 ], [ -2, 2 ] ]);
##  [ [ 1, 4 ], [ 4, 1 ] ]
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
InstallGlobalFunction(CoxeterMatrixCartanMatrix,
function(cartm)
  local res, l, cs, ords, c, pos, m, cond, cc, i, j;
  res := IdentityMat(Length(cartm));
  l := Length(res);
  cs := [0, 1, 2, (3+ER(5))/2, 3, 2+ER(2), 4];
  ords := [2, 3, 4, 5, 6, 8, 0];
  for i in [1..l-1] do
    for j in [i+1..l] do
      c := cartm[i][j]*cartm[j][i];
      pos := Position(cs, c);
      if IsInt(pos) then
        m := ords[pos];
      else
        cond := Conductor(c);
        cc := [(E(2*cond)+E(2*cond)^-1)/2, (E(4*cond)+E(4*cond)^-1)/2];
        if c = 4*cc[1]^2 then 
          m := cond;
        elif c = 4*cc[2]^2 then
          m := 2*cond;
        else
          Error("no Cartan matrix given\n");
        fi;
      fi;
      res[i][j] := m;
      res[j][i] := m;
    od;
  od;
  return res;
end);

###########################################################################
##  
##  <#GAPDoc Label="CanSimpleRoots">
##  <ManSection >
##  <Heading>Simple roots and coroots</Heading>
##  <Filt Arg="grp" Name="CanSimpleRoots" Type="category"/>
##  <Returns><K>true</K> or <K>false</K></Returns>
##  <Attr Arg="grp" Name="SimpleRoots" />
##  <Returns>list of vectors</Returns>
##  <Attr Arg="grp" Name="SimpleCoroots" />
##  <Returns>list of vectors</Returns>
##  <Description>
##  <Ref Filt="CanSimpleRoots"/> is another basic filter of this package. It
##  means that simple roots and coroots  can be computed for the given group
##  <A>grp</A>. The  corresponding attributes  to get  the simple  roots and
##  coroots are <Ref Attr="SimpleRoots"/> and <Ref Attr="SimpleCoroots"/>.
##  For such groups <Ref Attr="GeneratingRoots"/> and <Ref 
##  Attr="GeneratingCoroots"/> return the simple roots and coroots, and the
##  generating reflections are the Coxeter generators, see Section&nbsp;<Ref
##  Sect="sec:CoxGrpCartanMat"/>.
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  

###########################################################################
##  
##  <#GAPDoc Label="CoxeterGroupAsStandardReflectionGroup">
##  <ManSection >
##  <Oper Arg="rts, crts" Name="CoxeterGroupAsStandardReflectionGroup" />
##  <Oper Arg="cmat" Name="CoxeterGroupAsStandardReflectionGroup" 
##        Label="for a Cartan or Coxeter matrix"/>
##  <Returns>a matrix group</Returns>
##  <Filt Name="IsStandardReflectionGroup" Arg="W" Type="category"/>
##  <Description>
##  In  the  first  form  <A>rts</A>   and  <A>crts</A>  must  be  lists  of
##  simple  roots  and corresponding  coroots  (that  means that  <C>crts  *
##  TransposedMat(rts)</C>  is a  Cartan matrix  as defined  above). In  the
##  second form  <A>cmat</A> must be a  Cartan matrix <C>C</C> or  a Coxeter
##  matrix (in this case a  corresponding Cartan matrix <C>C</C> is chosen);
##  here  the first form is  called with the (rows  of the) identity  matrix
##  as roots and <C>C</C> as coroots. <P/>
##  The result is a matrix group in the category 
##  <Ref Filt="IsStandardReflectionGroup"/>, its elements are the matrices 
##  of the reflection representation (acting on row vectors). This works for
##  finite and infinite Coxeter groups, but for finite ones the
##  representation as permutation group returned by 
##  <Ref Func="CoxeterGroup" Label="for a Cartan matrix"/> is usually
##  more efficient.
##  <Example><![CDATA[
##  gap> coxmat := [[1,3,3],[3,1,5],[3,5,1]];
##  [ [ 1, 3, 3 ], [ 3, 1, 5 ], [ 3, 5, 1 ] ]
##  gap> carmat := CartanMatrixCoxeterMatrix(coxmat);
##  [ [ 2, -1, -1 ], [ -1, 2, E(5)^2+E(5)^3 ], [ -1, E(5)^2+E(5)^3, 2 ] ]
##  gap> g1 := CoxeterGroupAsStandardReflectionGroup(coxmat);
##  <Coxeter group with 3 generators>
##  gap> g2 := CoxeterGroupAsStandardReflectionGroup(carmat);
##  <Coxeter group with 3 generators>
##  gap> g1 = g2;
##  true
##  gap> SimpleRoots(g2);
##  [ [ 1, 0, 0 ], [ 0, 1, 0 ], [ 0, 0, 1 ] ]
##  gap> SimpleCoroots(g2);
##  [ [ 2, -1, -1 ], [ -1, 2, E(5)^2+E(5)^3 ], [ -1, E(5)^2+E(5)^3, 2 ] ]
##  gap> Size(g2);
##  infinity
##  gap> mat := [[1,-1,0],[0,1,-1]];;
##  gap> IsCartanMatrix(mat*TransposedMat(mat));
##  true
##  gap> g3 := CoxeterGroupAsStandardReflectionGroup(mat, mat);
##  <Coxeter group of type A2>
##  gap> Print(g3, "\n");
##  CoxeterGroupAsStandardReflectionGroup( [ [ 1, -1, 0 ], [ 0, 1, -1 ] ], 
##  [ [ 1, -1, 0 ], [ 0, 1, -1 ] ] )
##  gap> Size(g3);
##  6
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
# for simple roots and coroots
InstallMethod(CoxeterGroupAsStandardReflectionGroup, ["IsMatrix", "IsMatrix"], 
function(rts, crts)
  local cm, one, res;
  cm := crts * TransposedMat(rts);
  # check if this is Cartan matrix?
  
  # we create empty matrix group
  one := ReflectionMatrix(rts[1], crts[1])^0;
  res := CHEVIE_EmptyFinitelyGeneratedGroup(one);
  SetFilterObj(res, IsStandardReflectionGroup);
  
  # Triggers some more filters, from this the group can be constructed
  # by the general methods for groups with generating roots.
  SetSimpleRoots(res, rts);
  SetSimpleCoroots(res, crts);
  
  # since we know it
  Setter(CartanMatrix)(res, cm);
  Setter(DimensionOfMatrixGroup)(res, Length(rts[1]));
  
  # for printing
  Setter(PrintNameAndArgs)(res, 
                   ["CoxeterGroupAsStandardReflectionGroup", [rts, crts]]);

  return res;
end);
InstallMethod(CoxeterGenerators, ["IsStandardReflectionGroup"],
              MatricesGeneratingReflections);


##  cm can be Coxeter matrix or Cartan matrix
InstallMethod(CoxeterGroupAsStandardReflectionGroup, ["IsMatrix"], 
function(mat)
  local   rank,  coxm,  cm,  res;
  
  rank := Length(mat);
  if mat[1][1]=1 then
    coxm := mat;
    cm := CartanMatrixCoxeterMatrix(coxm);
  else
    coxm := false;
    cm := mat;
  fi;
 
  res := CoxeterGroupAsStandardReflectionGroup(cm^0, cm);
  
  # if we know it
  if coxm <> false then
    Setter(CoxeterMatrix)(res, coxm);
  fi;

  # overwrite
  res!.PrintNameAndArgs := ["CoxeterGroupAsStandardReflectionGroup", [mat]];

  return res;
end);

###########################################################################
##  
##  <#GAPDoc Label="CoxeterGroupAsFpGroup">
##  <ManSection >
##  <Oper Arg="coxmat" Name="CoxeterGroupAsFpGroup" />
##  <Returns>a finitely presented group</Returns>
##  <Description>
##  This  function constructs  for a  given Coxeter  matrix <A>coxmat</A>  a
##  finitely presented group whose generators are Coxeter generators and the
##  relations are given by <A>coxmat</A>.
##  <Example><![CDATA[
##  gap> h3 := CoxeterGroupAsFpGroup([[1,5,3],[5,1,2],[3,2,1]]);
##  <Coxeter group with 3 generators>
##  gap> Size(h3);
##  120
##  gap> CanSimpleRoots(h3);
##  false
##  gap> RelatorsOfFpGroup(h3);
##  [ f1^2, (f1*f2)^5, (f1*f3)^3, f2^2, (f2*f3)^2, f3^2 ]
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
InstallMethod(CoxeterGroupAsFpGroup, ["IsMatrix"],  function(coxm)
  local   l,  f,  rel;
  l := Length(coxm);
  f := FreeGroup(l);
  rel := Concatenation(List([1..l], i-> List([i..l], 
                 j-> (f.(i)*f.(j))^coxm[i][j])));
  f := f/rel;
  Setter(CoxeterGenerators)(f, GeneratorsOfGroup(f));
  Setter(CoxeterMatrix)(f, coxm);
  Setter(PrintNameAndArgs)(f, ["CoxeterFpGroup", [coxm]]);
  return f;
end);


###########################################################################
##  
##  <#GAPDoc Label="ReflectionSubgroupCanCoxeter">
##  <ManSection >
##  <Heading>ReflectionSubgroup for CanCoxeterGenerators</Heading>
##  <Meth Arg="W, l" Name="ReflectionSubgroup" 
##                        Label="for CanCoxeterGenerators"/>
##  <Returns>a group</Returns>
##  <Filt Arg="U" Name="IsStandardParabolicSubgroup" Type="category"/>
##  <Returns><K>true</K> or <K>false</K></Returns>
##  <Description>
##  A reflection subgroup of a Coxeter group is again a Coxeter group (see 
##  <Cite Key="Dye90"/>). But in general we do not know  how to find Coxeter generators. Nevertheless,
##  in some  cases we can  find Coxeter  generators and then  the reflection
##  subgroups will be in <Ref Filt="CanCoxeterGenerators"/> as well.<P/>
##  
##  If  <M>W</M> is a Coxeter  group  with  generating  set  <M>S</M>,  then
##  any  reflection subgroup  of  <M>W</M> generated  by  a subset  <M>I</M>
##  of  <M>S</M>   is  also   a  Coxeter   group  with   Coxeter  generators
##  <M>I</M>.   In  this   case  the   reflection  subgroup   is  called   a
##  standard  parabolic  subgroup of  <A>W</A>,  it  has the  property  <Ref
##  Filt="IsStandardParabolicSubgroup"/>.
##  <P/>
##  If <M>W</M> is a finite Coxeter group with root system, then we can find
##  Coxeter generators for arbitrary reflection subgroups.
##  <Example><![CDATA[
##  gap> coxmat := [[1,3,3],[3,1,5],[3,5,1]];;
##  gap> g := CoxeterGroupAsStandardReflectionGroup(coxmat);
##  <Coxeter group with 3 generators>
##  gap> u := ReflectionSubgroup(g, [2,3]);;
##  gap> CanCoxeterGenerators(u);
##  true
##  gap> IsStandardParabolicSubgroup(u);
##  true
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
# this is for general Coxeter groups, we mark result as standard parabolic
# if possible, then we also have Coxeter generators
# (we use an immediate method that adds information to the result of
# an existing method)
DeclareProperty("CHEVIE_AddCoxeterInfoToSubgroup", CanGeneratingReflections and
HasReflectionParent);
InstallImmediateMethod(CHEVIE_AddCoxeterInfoToSubgroup, 
           CanGeneratingReflections and HasReflectionParent, 
function(U)
  local W, inc;
  # in general we can transfer filters to parabolic subgroups
  # (we will do better for finite W)
  W := ReflectionParent(U);
  if CanCoxeterGenerators(W) then
    inc := GeneratingReflectionsInclusion(U);
    if Length(Set(inc)) = Length(inc) and 
                         IsSubset([1..NrGeneratingReflections(W)], inc) then
      # in particular the generators are also CoxeterGenerators
      SetFilterObj(U, IsStandardParabolicSubgroup);
      Setter(CoxeterGenerators)(U, GeneratingReflections(U));
      if CanIsLeftDescending(W) then
        # there is a  method delegating to parent
        SetFilterObj(U, CanIsLeftDescending);
      fi;
    fi;
  fi;
  return true;
end);

###########################################################################
##  
##  <#GAPDoc Label="CoxeterGroup">
##  <ManSection >
##  <Func Arg="C" Name="CoxeterGroup" Label="for a Cartan matrix"/>
##  <Func Arg="M" Name="CoxeterGroup" Label="for a Coxeter matrix"/>
##  <Func Arg="rts, crts" Name="CoxeterGroup" 
##        Label="for simple roots and coroots"/>
##  <Returns>a Coxeter group</Returns>
##  <Description>
##  This function constructs a Coxeter group in its reflection 
##  representation. 
##  <P/>
##  In the first form the argument <A>C</A> is a Cartan matrix (see <Ref
##  Func="IsCartanMatrix"/>), and the simple roots are the standard basis 
##  vectors and the simple coroots are the rows of <A>C</A>. In the second 
##  form <A>M</A> is a Coxeter matrix (see <Ref Func="IsCoxeterMatrix"/>) 
##  and the Cartan matrix <C>CartanMatrixCoxeterMatrix(<A>M</A>)</C> is 
##  used (see <Ref Func="CartanMatrixCoxeterMatrix"/>). In the third form 
##  the simple roots <A>rts</A> and coroots <A>crts</A> are given 
##  explicitly, they must be linearly independent and 
##  <C><A>crts</A> * TransposedMat(<A>rts</A>)</C> must be a Cartan matrix.
##  A finite Coxeter group can also be constructed from its type, see
##  <Ref Func="CoxeterGroup" Label="for series and rank"/>.
##  <P/>
##  If the Coxeter group is finite (see <Ref Func="IsFiniteCoxeterMatrix"/>)
##  then the result is a permutation group on the roots, see 
##  <Ref Func="CoxeterGroupPermutingRoots"/>. Otherwise the result is a 
##  matrix group in the reflection representation, see <Ref 
##  Oper="CoxeterGroupAsStandardReflectionGroup"/>.
##  <Example><![CDATA[
##  gap> W := CoxeterGroup([[2,-1],[-3,2]]);   # type G2
##  <Coxeter group of type G2>
##  gap> IsPermGroup(W); Size(W); NrPositiveRoots(W);
##  true
##  12
##  6
##  gap> RootsBySimples(W){[1..6]};
##  [ [ 1, 0 ], [ 0, 1 ], [ 1, 1 ], [ 1, 2 ], [ 1, 3 ], [ 2, 3 ] ]
##  gap> H3 := CoxeterGroup([[1,3,2],[3,1,5],[2,5,1]]);;
##  gap> Size(H3); NrPositiveRoots(H3);
##  120
##  15
##  gap> A2aff := CoxeterGroup([[2,-1,-1],[-1,2,-1],[-1,-1,2]]);
##  <Coxeter group of type Aff(A2)>
##  gap> IsMatrixGroup(A2aff); Size(A2aff);
##  true
##  infinity
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
##  <#GAPDoc Label="CoxeterGroupSeriesRank">
##  <ManSection >
##  <Func Arg="series, rank, ...[, opt]" Name="CoxeterGroup" 
##        Label="for series and rank"/>
##  <Returns>a finite Coxeter group</Returns>
##  <Description>
##  This function constructs a finite Coxeter group of a given type as
##  permutation group on its roots, see <Ref 
##  Func="CoxeterGroupPermutingRoots"/>. The arguments describe the type 
##  as for <Ref Func="ReflectionTypeFromArgs"/>: a series and a rank, 
##  possibly followed by further data like the bond for series <C>"I"</C>,
##  and possibly further series and ranks for reducible groups. 
##  The simple roots are the standard basis vectors and the simple coroots
##  are the rows of the corresponding Cartan matrix (see <Ref 
##  Meth="CartanMatrix" Label="for reflection types"/> and <Ref Func="CoxeterGroup"
##  Label="for a Cartan matrix"/>).
##  <P/>
##  The given type is stored as <Ref Attr="ReflectionType"/> of the result
##  (this matters for <C>"C", 2</C> which would otherwise be recognized 
##  as type <M>B_2</M> with reversed generators), except for degenerate 
##  cases like <C>"D", 2</C> or <C>"I", 2, 6</C>, which get the 
##  recognized types <M>A_1 \times A_1</M> and <M>G_2</M>. 
##  <P/>
##  The optional last argument <A>opt</A> can be one of the following 
##  strings.
##  <List>
##  <Mark><C>"sc"</C></Mark>
##  <Item>The simple coroots are the standard basis vectors and the simple
##  roots are the columns of the Cartan matrix (for Weyl groups this 
##  corresponds to the root datum of the simply connected group, instead 
##  of the adjoint group).</Item>
##  <Mark><C>"bourbaki"</C></Mark>
##  <Item>This is only possible for (products of) types <M>A_l, B_l, C_l, 
##  D_l, E_6, E_7, E_8, F_4, G_2</M>. The simple roots are the vectors 
##  given in the tables (<Q>Planches</Q>) at the end of <Cite Key="Bou68"/>,
##  with respect to the standard basis of the euclidean space used there,
##  and the simple coroots are <M>2 r / (r, r)</M> for the simple roots 
##  <M>r</M>, where <M>(.,.)</M> is the standard scalar product. For 
##  products of types the ambient spaces are joined as direct sum. Note
##  that for types <M>A_l</M>, <M>E_6</M>, <M>E_7</M> and <M>G_2</M> the 
##  roots do not span the whole space. The simple roots are ordered as in 
##  <Cite Key="Bou68"/>, for types <M>B_l</M>, <M>C_l</M>, <M>D_l</M> and
##  <M>G_2</M> this is the reverse of the ordering used in this package 
##  for the other variants of this function (the <C>indices</C> component 
##  of the <Ref Attr="ReflectionType"/> shows this).</Item>
##  </List>
##  <Example><![CDATA[
##  gap> W := CoxeterGroup("E", 6);
##  <Coxeter group of type E6>
##  gap> Size(W); NrPositiveRoots(W);
##  51840
##  36
##  gap> W := CoxeterGroup("A", 2, "I", 2, 5);
##  <Coxeter group of type A2xI2(5)>
##  gap> W := CoxeterGroup("B", 2, "sc");
##  <Coxeter group of type B2>
##  gap> GeneratingRoots(W); GeneratingCoroots(W);
##  [ [ 2, -1 ], [ -2, 2 ] ]
##  [ [ 1, 0 ], [ 0, 1 ] ]
##  gap> W := CoxeterGroup("B", 3, "bourbaki");;
##  gap> GeneratingRoots(W);
##  [ [ 1, -1, 0 ], [ 0, 1, -1 ], [ 0, 0, 1 ] ]
##  gap> GeneratingCoroots(W);
##  [ [ 1, -1, 0 ], [ 0, 1, -1 ], [ 0, 0, 2 ] ]
##  gap> ReflectionType(W)[1].indices;
##  [ 3, 2, 1 ]
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
##  simple roots as in Bourbaki's tables, block diagonal for reducible types
BindGlobal("CHEVIE_RootsBourbaki", function(type)
  local res, n, rts, s, t, r;
  res := [];
  n := 0;
  for t in type do
    s := t.series;
    if s = "B" and IsBound(t.cartanType) and t.cartanType = 1 then
      s := "C";
    elif s = "B" and t.cartanType <> 2 or 
         s in ["F", "G"] and t.cartanType <> 1 or
         not s in ["A", "B", "D", "E", "F", "G"] then
      Error("CoxeterGroup: \"bourbaki\" only for types A, B, C, D, ",
            "E, F, G");
    fi;
    Add(res, CHEVIE.GetData("RootsBourbaki", s, t.rank));
    n := n + Length(res[Length(res)][1]);
  od;
  rts := [];
  s := 0;
  for t in res do
    for r in t do
      Add(rts, Concatenation(0 * [1..s], r, 0 * [s+Length(r)+1..n]));
    od;
    s := s + Length(t[1]);
  od;
  return rts;
end);

InstallGlobalFunction(CoxeterGroup, function(arg...)
  local la, coxm, type, bourbaki, C, rts, crts, W, rt, t;
  la := Length(arg);
  coxm := fail;
  type := fail;
  bourbaki := false;
  if la = 1 and IsCoxeterWord(arg[1]) then
    # the group of a Coxeter word
    return arg[1]!.group;
  elif la > 0 and IsString(arg[1]) and Length(arg[1]) > 0 then
    # arguments describing types, we keep the given type (e.g., "C", 2 
    # instead of the recognized "B", 2)
    if arg[la] = "bourbaki" then
      type := CallFuncList(ReflectionTypeFromArgs, arg{[1..la-1]});
      rts := CHEVIE_RootsBourbaki(type);
      crts := List(rts, r-> 2/(r*r) * r);
      C := crts * TransposedMat(rts);
      bourbaki := true;
    elif arg[la] = "sc" then
      type := CallFuncList(ReflectionTypeFromArgs, arg{[1..la-1]});
      C := CartanMatrix(type);
      rts := TransposedMat(C);
      crts := IdentityMat(Length(C));
    else
      type := CallFuncList(ReflectionTypeFromArgs, arg);
      C := CartanMatrix(type);
      rts := IdentityMat(Length(C));
      crts := C;
    fi;
  elif la = 0 or (la = 1 and arg[1] = []) then
    rts := [];
    crts := [];
    C := [];
  elif la = 2 and IsMatrix(arg[1]) and IsMatrix(arg[2]) then
    rts := arg[1];
    crts := arg[2];
    C := crts * TransposedMat(rts);
  elif la = 1 and IsMatrix(arg[1]) then
    if ForAll([1..Length(arg[1])], i-> arg[1][i][i] = 1) then
      if not IsCoxeterMatrix(arg[1]) then
        Error("CoxeterGroup: argument is not a Coxeter matrix");
      fi;
      coxm := arg[1];
      C := CartanMatrixCoxeterMatrix(coxm);
    else
      C := arg[1];
    fi;
    rts := IdentityMat(Length(C));
    crts := C;
  else
    Error("CoxeterGroup: arguments must be a Cartan or Coxeter matrix, ",
          "or simple roots and coroots");
  fi;
  if not IsCartanMatrix(C) then
    Error("CoxeterGroup: no Cartan matrix given");
  fi;
  if coxm = fail then
    coxm := CoxeterMatrixCartanMatrix(C);
  fi;
  if Length(C) = 0 or IsFiniteCoxeterMatrix(coxm) then
    W := CoxeterGroupPermutingRoots(rts, crts);
  else
    W := CoxeterGroupAsStandardReflectionGroup(rts, crts);
  fi;
  SetCoxeterMatrix(W, coxm);
  # keep the given type only if it is not degenerate (like D2 = A1xA1, 
  # D3 = A3, I2(6) = G2), but allow C instead of B
  if bourbaki then
    # the ordering of the generators is different, we use the recognized
    # type, but with C2 instead of B2 if given
    rt := StructuralCopy(ReflectionTypeCartanMatrix(C));
    for t in type do
      if t.series = "B" and t.rank = 2 and t.cartanType = 1 then
        t := First(rt, a-> Set(a.indices) = Set(t.indices));
        t.cartanType := 1;
        t.indices := Reversed(t.indices);
      fi;
    od;
    SetReflectionType(W, rt);
  elif type <> fail then
    rt := ReflectionTypeCartanMatrix(C);
    if Length(rt) = Length(type) and ForAll([1..Length(rt)], i-> 
           rt[i].rank = type[i].rank and 
           (rt[i].series = type[i].series or 
            IsSubset(["B", "C"], [rt[i].series, type[i].series]))) then
      SetReflectionType(W, type);
    fi;
  fi;
  W!.PrintNameAndArgs := ["CoxeterGroup", arg];
  return W;
end);

##  for groups with simple roots the Coxeter matrix is determined by the
##  Cartan matrix (this also works for infinite groups)
InstallMethod(CoxeterMatrix, ["CanSimpleRoots"],
W-> CoxeterMatrixCartanMatrix(CartanMatrix(W)) );

##  viewing Coxeter groups (methods for groups with known type will 
##  have higher rank)
InstallMethod(ViewString, "for Coxeter groups", 
              [CanCoxeterGenerators], SUM_FLAGS+1,
function(W)
  local n;
  n := Length(CoxeterGenerators(W));
  if n = 1 then
    return "<Coxeter group with 1 generator>";
  fi;
  return Concatenation("<Coxeter group with ", String(n), " generators>");
end);
