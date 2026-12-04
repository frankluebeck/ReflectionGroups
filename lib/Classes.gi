############################################################################
##
#W  Classes.gi            GAP package ReflectionGroups          Frank Lübeck
##
##  The files Classes.g{d,i} contain the conjugacy classes, irreducible
##  characters and related information for finite reflection groups with
##  known reflection type, using the data collections.
##

##  the reflection type if it is known and finite, otherwise fail
BindGlobal("CHEVIE_FiniteTypeOrFail", function(W)
  local type;
  type := ReflectionType(W);
  if type = fail or
     ForAny(type, t-> IsBound(t.affine) and t.affine = true) then
    return fail;
  fi;
  return type;
end);

##  data for all components, or fail
BindGlobal("CHEVIE_ComponentsData", function(W, func)
  local type, res;
  type := CHEVIE_FiniteTypeOrFail(W);
  if type = fail then
    return fail;
  fi;
  res := List(type, t-> TypeData(func, t));
  if fail in res then
    return fail;
  fi;
  return res;
end);

##  ClassInfo and CharInfo records of components (computed only once)
DeclareAttribute("CHEVIE_ClassInfos", CanGeneratingReflections);
InstallMethod(CHEVIE_ClassInfos, [CanGeneratingReflections],
              W-> CHEVIE_ComponentsData(W, "ClassInfo"));
DeclareAttribute("CHEVIE_CharInfos", CanGeneratingReflections);
InstallMethod(CHEVIE_CharInfos, [CanGeneratingReflections],
              W-> CHEVIE_ComponentsData(W, "CharInfo"));

##  combine data of components
BindGlobal("CHEVIE_CombineComponents", function(infos, f, comb)
  return List(Cartesian(List(infos, f)), comb);
end);

###########################################################################
##
##  <#GAPDoc Label="WordsClassRepresentatives">
##  <ManSection >
##  <Attr Arg="W" Name="WordsClassRepresentatives" />
##  <Oper Arg="W, word" Name="ElementWordGeneratingReflections" />
##  <Attr Arg="W" Name="ClassParameters" Label="for reflection groups"/>
##  <Attr Arg="W" Name="ClassNames" Label="for reflection groups"/>
##  <Meth Arg="W" Name="ConjugacyClasses" Label="for reflection groups"/>
##  <Returns>a list</Returns>
##  <Description>
##  Let <A>W</A> be a finite reflection group with known reflection type
##  (see <Ref Attr="ReflectionType"/>). Then the conjugacy classes of
##  <A>W</A> are given in a fixed ordering (that of the data of this 
##  package) as follows.
##  <P/>
##  <Ref Attr="WordsClassRepresentatives"/> returns a list of words in the
##  generating reflections (lists of their positions) of representatives
##  of the classes; for Coxeter groups these representatives have minimal
##  length in their class. The element for such a word is returned by
##  <Ref Oper="ElementWordGeneratingReflections"/>.
##  <P/>
##  <Ref Attr="ClassParameters" Label="for reflection groups"/> returns a
##  list of parameters of the classes, each parameter is a list with one
##  entry for each irreducible component of <A>W</A>.
##  <Ref Attr="ClassNames" Label="for reflection groups"/> returns the list
##  of strings with names of the classes, with the option <C>TeX</C> these
##  names are given in &TeX; notation.
##  <P/>
##  <Ref Meth="ConjugacyClasses" Label="for reflection groups"/> returns
##  the conjugacy classes of <A>W</A> in the same ordering, with these
##  representatives; these classes are viewed by their names in <Ref 
##  Attr="ClassNames" Label="for reflection groups"/>, in the form 
##  <C>&lt;A1+~A1&gt;</C> (<C>Print</C> shows them as usual). (For an 
##  exception see <Ref Filt="IsNaturalSymmetricReflectionGroup"/>.)
##  <Example><![CDATA[
##  gap> W := CoxeterGroup("G", 2);;
##  gap> WordsClassRepresentatives(W);
##  [ [  ], [ 2 ], [ 1 ], [ 1, 2 ], [ 1, 2, 1, 2 ], [ 1, 2, 1, 2, 1, 2 ] ]
##  gap> ClassNames(W);
##  [ "A0", "~A1", "A1", "G2", "A2", "A1+~A1" ]
##  gap> ClassNames(W : TeX)[6];
##  "A_1+\\tilde A_1"
##  gap> List(ConjugacyClasses(W), Size);
##  [ 1, 3, 3, 2, 2, 1 ]
##  gap> ConjugacyClasses(W);
##  [ <A0>, <~A1>, <A1>, <G2>, <A2>, <A1+~A1> ]
##  gap> Print(ConjugacyClasses(W)[4], "\n");
##  ConjugacyClass( CoxeterGroup( "G", 2 ), ( 1,11,12, 7, 5, 6)( 2, 4, 3, 8,10, 9
##   ) )
##  gap> W := CoxeterGroup("A", 1, "B", 2);;
##  gap> ClassParameters(W){[1..3]};
##  [ [ [ 1, 1 ], [ [ 1, 1 ], [  ] ] ], [ [ 1, 1 ], [ [ 1 ], [ 1 ] ] ], 
##    [ [ 1, 1 ], [ [  ], [ 1, 1 ] ] ] ]
##  gap> ClassNames(W){[1..3]};
##  [ "11,11.", "11,1.1", "11,.11" ]
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
InstallMethod(ElementWordGeneratingReflections,
              [CanGeneratingReflections, IsList],
function(W, word)
  local gens, res, i;
  gens := GeneratingReflections(W);
  res := One(W);
  for i in word do
    res := res * gens[i];
  od;
  return res;
end);

InstallMethod(WordsClassRepresentatives, "via data",
              [CanGeneratingReflections],
function(W)
  local ci, type;
  ci := CHEVIE_ClassInfos(W);
  if ci = fail then
    TryNextMethod();
  fi;
  type := ReflectionType(W);
  return CHEVIE_CombineComponents([1..Length(ci)],
           i-> List(ci[i].classtext, w-> type[i].indices{w}),
           Concatenation);
end);

InstallMethod(ClassParameters, "via data", [CanGeneratingReflections],
function(W)
  local ci;
  ci := CHEVIE_ClassInfos(W);
  if ci = fail then
    TryNextMethod();
  fi;
  return CHEVIE_CombineComponents(ci, c-> c.classparams, IdFunc);
end);

InstallMethod(CHEVIE_TeXClassNames, "via data", [CanGeneratingReflections],
function(W)
  local ci;
  ci := CHEVIE_ClassInfos(W);
  if ci = fail then
    TryNextMethod();
  fi;
  return CHEVIE_CombineComponents(ci, c-> c.classnames,
           l-> JoinStringsWithSeparator(l, ","));
end);

InstallMethod(ClassNames, "via data", [CanGeneratingReflections],
function(W)
  local ci;
  ci := CHEVIE_ClassInfos(W);
  if ci = fail then
    TryNextMethod();
  fi;
  return CHEVIE_CombineComponents(ci, c-> List(c.classnames, TeXStrip),
           l-> JoinStringsWithSeparator(l, ","));
end);

# the conjugacy classes in the ordering of the data (or fail)
InstallMethod(CHEVIE_DataConjugacyClasses, [CanGeneratingReflections],
function(W)
  local ci, sizes, res, cl, w, i;
  ci := CHEVIE_ClassInfos(W);
  if ci = fail then
    return fail;
  fi;
  sizes := CHEVIE_CombineComponents(ci, c-> c.classes, Product);
  res := [];
  for i in [1..Length(sizes)] do
    w := WordsClassRepresentatives(W)[i];
    cl := ConjugacyClass(W, ElementWordGeneratingReflections(W, w));
    SetSize(cl, sizes[i]);
    SetCHEVIE_ClassName(cl, ClassNames(W)[i]);
    Add(res, cl);
  od;
  return res;
end);

# classes from the data are viewed by their names (Print is not changed)
InstallMethod(ViewString, "for classes with a name from the data",
              [IsConjugacyClassGroupRep and HasCHEVIE_ClassName], 1,
cl-> Concatenation("<", CHEVIE_ClassName(cl), ">"));
InstallMethod(ViewObj, "for classes with a name from the data",
              [IsConjugacyClassGroupRep and HasCHEVIE_ClassName], 1,
function(cl)
  Print(ViewString(cl));
end);

# For GAP's natural symmetric groups GAP's own methods for conjugacy 
# classes and character tables are used (to be compatible with GAP), the
# functions of this package use the data ordering internally.
InstallMethod(ConjugacyClasses, "for reflection groups via data",
              [CanGeneratingReflections and IsGroup],
              SUM_FLAGS,
function(W)
  local res;
  if HasIsNaturalSymmetricGroup(W) and IsNaturalSymmetricGroup(W) then
    TryNextMethod();
  fi;
  res := CHEVIE_DataConjugacyClasses(W);
  if res = fail then
    TryNextMethod();
  fi;
  return res;
end);

# position of the class of x in CHEVIE_DataConjugacyClasses(W)
InstallMethod(CHEVIE_ClassPositionsData, [CanGeneratingReflections],
function(W)
  local cl, res, i;
  cl := CHEVIE_DataConjugacyClasses(W);
  res := [];
  for i in [1..Length(cl)] do
    res[PositionConjugacyClass(W, Representative(cl[i]))] := i;
  od;
  return res;
end);

BindGlobal("CHEVIE_PositionClass", function(W, x)
  local p;
  p := PositionConjugacyClass(W, x);
  if IsIdenticalObj(ConjugacyClasses(W), CHEVIE_DataConjugacyClasses(W)) then
    return p;
  fi;
  return CHEVIE_ClassPositionsData(W)[p];
end);

###########################################################################
##
##  <#GAPDoc Label="CharacterParameters">
##  <ManSection >
##  <Attr Arg="W" Name="CharacterParameters" Label="for reflection groups"/>
##  <Attr Arg="W" Name="CharacterNames" Label="for reflection groups"/>
##  <Attr Arg="W" Name="LowestPowerFakeDegrees" />
##  <Attr Arg="W" Name="HighestPowerFakeDegrees" />
##  <Attr Arg="W" Name="LowestPowerGenericDegrees" />
##  <Attr Arg="W" Name="HighestPowerGenericDegrees" />
##  <Attr Arg="W" Name="PositionId" />
##  <Attr Arg="W" Name="PositionDet" />
##  <Attr Arg="W" Name="PositionsExteriorPowersReflection" />
##  <Returns>a list or an integer</Returns>
##  <Description>
##  Let <A>W</A> be a finite reflection group with known reflection type
##  (see <Ref Attr="ReflectionType"/>). Then the irreducible characters of
##  <A>W</A> are given in a fixed ordering (that of the data of this 
##  package), and these attributes describe them.
##  <P/>
##  <Ref Attr="CharacterParameters" Label="for reflection groups"/> returns
##  a list of parameters for the characters, each parameter is a list with
##  one entry for each irreducible component of <A>W</A>.
##  <Ref Attr="CharacterNames" Label="for reflection groups"/> returns the
##  list of strings with names of the characters, with the option 
##  <C>TeX</C> these names are given in &TeX; notation.
##  <P/>
##  The next four attributes return the lists of the valuations and
##  degrees of the fake degrees and of the generic degrees of the
##  characters (often called <M>b_\chi, B_\chi, a_\chi, A_\chi</M>).
##  (For the groups <M>G(p,q,r)</M> with <M>1 &lt; q &lt; p</M> the 
##  values <M>a_\chi, A_\chi</M> are not yet available.)
##  <P/>
##  <Ref Attr="PositionId"/> and <Ref Attr="PositionDet"/> return the
##  positions of the trivial character and of the determinant of the
##  reflection representation. For irreducible <A>W</A> of rank <M>r</M>
##  the attribute <Ref Attr="PositionsExteriorPowersReflection"/> returns
##  the list of positions of the <M>i</M>-th exterior powers of the
##  reflection representation, for <M>i = 0, \ldots, r</M>.
##  <Example>
##  gap> W := CoxeterGroup("G", 2);;
##  gap> CharacterNames(W);
##  [ "phi{1,0}", "phi{1,6}", "phi{1,3}'", "phi{1,3}''", "phi{2,1}", "phi{2,2}" ]
##  gap> CharacterNames(W : TeX)[3];
##  "\\phi_{1,3}'"
##  gap> LowestPowerFakeDegrees(W); LowestPowerGenericDegrees(W);
##  [ 0, 6, 3, 3, 1, 2 ]
##  [ 0, 6, 1, 1, 1, 1 ]
##  gap> PositionId(W); PositionDet(W); PositionsExteriorPowersReflection(W);
##  1
##  2
##  [ 1, 5, 2 ]
##  gap> W := ComplexReflectionGroup(4);;
##  gap> CharacterNames(W);
##  [ "phi{1,0}", "phi{1,4}", "phi{1,8}", "phi{2,5}", "phi{2,3}", "phi{2,1}", 
##    "phi{3,2}" ]
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
InstallMethod(CharacterParameters, "via data", [CanGeneratingReflections],
function(W)
  local ci;
  ci := CHEVIE_CharInfos(W);
  if ci = fail then
    TryNextMethod();
  fi;
  return CHEVIE_CombineComponents(ci, c-> c.charparams, IdFunc);
end);

InstallMethod(CHEVIE_TeXCharacterNames, "via data", [CanGeneratingReflections],
function(W)
  local ci;
  ci := CHEVIE_CharInfos(W);
  if ci = fail then
    TryNextMethod();
  fi;
  return CHEVIE_CombineComponents(ci, c-> c.charnames,
           l-> JoinStringsWithSeparator(l, ","));
end);

InstallMethod(CharacterNames, "via data", [CanGeneratingReflections],
function(W)
  local ci;
  ci := CHEVIE_CharInfos(W);
  if ci = fail then
    TryNextMethod();
  fi;
  return CHEVIE_CombineComponents(ci, c-> List(c.charnames, TeXStrip),
           l-> JoinStringsWithSeparator(l, ","));
end);

BindGlobal("CHEVIE_InstallCharInfoSum", function(attr, f)
  InstallMethod(attr, "via data", [CanGeneratingReflections],
  function(W)
    local ci;
    ci := CHEVIE_CharInfos(W);
    if ci = fail or ForAny(ci, c-> not IsBound(c.(f))) then
      TryNextMethod();
    fi;
    return CHEVIE_CombineComponents(ci, c-> c.(f), Sum);
  end);
end);
CHEVIE_InstallCharInfoSum(LowestPowerFakeDegrees, "b");
CHEVIE_InstallCharInfoSum(HighestPowerFakeDegrees, "B");
CHEVIE_InstallCharInfoSum(LowestPowerGenericDegrees, "a");
CHEVIE_InstallCharInfoSum(HighestPowerGenericDegrees, "A");

InstallMethod(PositionsExteriorPowersReflection, "via data",
              [CanGeneratingReflections],
function(W)
  local ci;
  ci := CHEVIE_CharInfos(W);
  if ci = fail then
    TryNextMethod();
  fi;
  if Length(ci) = 0 then
    return [1];
  elif Length(ci) > 1 then
    Error("PositionsExteriorPowersReflection: group must be irreducible");
  fi;
  return ci[1].extRefl;
end);

##  from the character table
InstallMethod(PositionId, "via character table", [CanGeneratingReflections],
function(W)
  local irr;
  irr := Irr(CHEVIE_DataCharacterTable(W));
  return PositionProperty(irr, x-> ForAll(x, a-> a = 1));
end);

InstallMethod(PositionDet, "via character table",
              [CanGeneratingReflections],
function(W)
  local ev, det, irr;
  if CanGeneratingRoots(W) then
    ev := EigenvaluesGeneratingReflections(W);
  else
    ev := ListWithIdenticalEntries(Length(GeneratingReflections(W)), -1);
  fi;
  det := List(WordsClassRepresentatives(W), w-> Product(ev{w}));
  irr := Irr(CHEVIE_DataCharacterTable(W));
  return PositionProperty(irr, x-> ValuesOfClassFunction(x) = det);
end);

###########################################################################
##
##  <#GAPDoc Label="CharacterTableReflGrp">
##  <ManSection >
##  <Meth Arg="W" Name="CharacterTable" Label="for reflection groups"/>
##  <Returns>a character table</Returns>
##  <Description>
##  For a finite reflection group <A>W</A> with known reflection type the
##  character table is constructed from the data collections. It is an
##  ordinary character table of &GAP; with underlying group <A>W</A>, its
##  classes are <C>ConjugacyClasses(<A>W</A>)</C> (see <Ref
##  Meth="ConjugacyClasses" Label="for reflection groups"/>) and its
##  characters are in the ordering described in <Ref
##  Attr="CharacterParameters" Label="for reflection groups"/>. The table
##  has the attributes <Ref BookName="Reference" Attr="ClassParameters"/>,
##  <Ref BookName="Reference" Attr="CharacterParameters"/> and
##  <Ref BookName="Reference" Attr="CharacterNames"/> as for <A>W</A>.
##  <P/>
##  For the groups <M>G(p,q,r)</M> with <M>q > 1</M> the table is computed
##  by Clifford theory from the table of <M>G = G(p,1,r)</M> (the generic 
##  table of a wreath product), generalizing the construction of type 
##  <M>D_r</M> from <M>B_r</M>: <M>G(p,q,r)</M> is a normal subgroup of 
##  <M>G</M> with cyclic quotient of order <M>q</M>, generated by the image
##  of <M>t = </M><C>diag(E(p),1,...,1)</C>. An irreducible character 
##  <M>\chi_\lambda</M> of <M>G</M> (<M>\lambda</M> a <M>p</M>-tuple of 
##  partitions) whose stabilizer under the rotation of <M>\lambda</M> by 
##  <M>p/q</M> positions has order <M>s</M> restricts to a sum of 
##  <M>s</M> irreducible characters. Their values are obtained from the 
##  linear combinations <M>\psi_z = \sum_i \zeta_s^{iz} 
##  \chi_{\lambda,i}</M>, whose values on the classes of <M>G(p,q,r)</M> 
##  (the classes of <M>G</M> split into pieces <M>t^j C_0 t^{-j}</M>) are 
##  given by values of characters of smaller groups <M>G(p,1,r/s')</M> 
##  with <M>s'</M> dividing <M>s</M> (details are in the comments of the 
##  data file <F>data/CharTable.g</F>).
##  <Example><![CDATA[
##  gap> W := CoxeterGroup("B", 2);;
##  gap> t := CharacterTable(W);
##  CharacterTable( <Coxeter group of type B2> )
##  gap> Display(t);
##  W(B2)
##  
##       2  3  2  3  2  2
##  
##         1a 2a 2b 2c 4a
##  
##  11.     1  1  1 -1 -1
##  1.1     2  . -2  .  .
##  .11     1 -1  1 -1  1
##  2.      1  1  1  1  1
##  .2      1 -1  1  1 -1
##  gap> CharacterParameters(t);
##  [ [ [ [ 1, 1 ], [  ] ] ], [ [ [ 1 ], [ 1 ] ] ], [ [ [  ], [ 1, 1 ] ] ], 
##    [ [ [ 2 ], [  ] ] ], [ [ [  ], [ 2 ] ] ] ]
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
# the character table in the ordering of the data (or fail)
InstallMethod(CHEVIE_DataCharacterTable, [CanGeneratingReflections],
function(W)
  local irrs, irr, ci, sizes, orders, tbl, a;
  irrs := CHEVIE_ComponentsData(W, "CharTable");
  if irrs = fail or CHEVIE_DataConjugacyClasses(W) = fail then
    return fail;
  fi;
  irr := [[1]];
  for a in irrs do
    irr := KroneckerProduct(irr, a);
  od;
  ci := CHEVIE_ClassInfos(W);
  sizes := CHEVIE_CombineComponents(ci, c-> c.classes, Product);
  orders := CHEVIE_CombineComponents(ci, c-> c.orders, Lcm);
  tbl := rec(
    UnderlyingCharacteristic := 0,
    UnderlyingGroup := W,
    ConjugacyClasses := CHEVIE_DataConjugacyClasses(W),
    Size := Size(W),
    SizesConjugacyClasses := sizes,
    SizesCentralizers := List(sizes, x-> Size(W)/x),
    OrdersClassRepresentatives := orders,
    Identifier := Concatenation("W(", ReflectionName(W), ")"),
    ClassParameters := ClassParameters(W),
    CharacterParameters := CharacterParameters(W),
    CharacterNames := CharacterNames(W),
    InfoText := "constructed from the CHEVIE data"
  );
  ConvertToCharacterTableNC(tbl);
  SetIrr(tbl, List(irr, x-> Character(tbl, x)));
  return tbl;
end);

InstallMethod(OrdinaryCharacterTable, "for reflection groups via data",
              [CanGeneratingReflections and IsGroup],
              SUM_FLAGS,
function(W)
  local res;
  if HasIsNaturalSymmetricGroup(W) and IsNaturalSymmetricGroup(W) then
    TryNextMethod();
  fi;
  res := CHEVIE_DataCharacterTable(W);
  if res = fail then
    TryNextMethod();
  fi;
  return res;
end);


##  The option TeX for ClassNames and CharacterNames. These methods have 
##  higher rank than the getters for stored attribute values. To avoid that
##  the TeX names are stored as attribute values, the plain names are 
##  computed and stored first (then the result of the method is not stored).
BindGlobal("CHEVIE_TeXNamesMethod", function(attr, texattr)
  return function(W)
    local res;
    if ValueOption("TeX") <> true then
      TryNextMethod();
    fi;
    PushOptions(rec(TeX := fail));
    attr(W);
    res := texattr(W);
    PopOptions();
    return res;
  end;
end);
InstallMethod(ClassNames, "with option TeX", [CanGeneratingReflections], 
              GETTER_FLAGS + SUM_FLAGS, 
              CHEVIE_TeXNamesMethod(ClassNames, CHEVIE_TeXClassNames));
InstallMethod(ClassNames, "with option TeX", [IsReflectionCoset], 
              GETTER_FLAGS + SUM_FLAGS, 
              CHEVIE_TeXNamesMethod(ClassNames, CHEVIE_TeXClassNames));
InstallMethod(CharacterNames, "with option TeX", [CanGeneratingReflections],
              GETTER_FLAGS + SUM_FLAGS, 
              CHEVIE_TeXNamesMethod(CharacterNames, CHEVIE_TeXCharacterNames));
InstallMethod(CharacterNames, "with option TeX", [IsReflectionCoset], 
              GETTER_FLAGS + SUM_FLAGS, 
              CHEVIE_TeXNamesMethod(CharacterNames, CHEVIE_TeXCharacterNames));
