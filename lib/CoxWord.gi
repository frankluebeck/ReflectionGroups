############################################################################
##  
#W  CoxWord.gi            GAP package ReflectionGroups          Frank Lübeck
##  
##  The files CoxWord.g{d,i} contain functions to create, reduce, multiply
##  and evaluate Coxeter words.
##  

# Coxeter words are component objects with components 'word' (list of 
# indices of Coxeter generators) and 'group' (a group in 
# CanCoxeterGenerators)
BindGlobal("CoxeterWordType", NewType(CoxeterWordsFamily, 
           IsCoxeterWord and IsComponentObjectRep and IsAttributeStoringRep));

BindGlobal("CHEVIE_NewCoxeterWord", function(W, l, red)
  local res;
  res := Objectify(CoxeterWordType, rec(word := Immutable(l), group := W));
  if red then
    SetIsReducedCoxeterWord(res, true);
  fi;
  return res;
end);

###########################################################################
##  
##  <#GAPDoc Label="CoxeterWord">
##  <ManSection >
##  <Heading>Coxeter words</Heading>
##  <Oper Arg="W, l[, true]" Name="CoxeterWord" Label="for a list"/>
##  <Oper Arg="W, w" Name="CoxeterWord" Label="for an element"/>
##  <Oper Arg="W, wd" Name="CoxeterWord" Label="for a Coxeter word"/>
##  <Filt Arg="obj" Name="IsCoxeterWord" Type="category" />
##  <Prop Arg="wd" Name="IsReducedCoxeterWord" />
##  <Returns>a Coxeter word</Returns>
##  <Description>
##  A <E>Coxeter word</E> for an element <M>w</M> of a Coxeter group 
##  <M>W</M> with Coxeter generators <M>s_1, \ldots, s_n</M> is a sequence 
##  <M>i_1, \ldots, i_k</M> of integers in <M>\{1, \ldots, n\}</M> such that
##  <M>w = s_{i_1} \cdots s_{i_k}</M>.
##  In this package Coxeter words are objects in the category <Ref
##  Filt="IsCoxeterWord"/>, they store the list of indices and the Coxeter 
##  group <M>W</M>. 
##  <P/>
##  In the first form <A>W</A> is a group in <Ref
##  Filt="CanCoxeterGenerators"/> and <A>l</A> is a list of indices of
##  elements in <C>CoxeterGenerators(<A>W</A>)</C>; the result is the 
##  corresponding Coxeter word. If the optional third argument <K>true</K>
##  is given, the word is marked as reduced, see <Ref 
##  Prop="IsReducedCoxeterWord"/> (this is not checked).
##  <P/>
##  In the second form the group <A>W</A> must be in <Ref
##  Filt="CanIsLeftDescending"/> and <A>w</A> is an element of <A>W</A>.
##  The result is the lexicographically smallest reduced Coxeter word for 
##  <A>w</A>, it is found by repeatedly taking the first left descending 
##  generator, see <Ref Oper="FirstLeftDescending"/>. 
##  <P/>
##  In the third form a Coxeter word <A>wd</A> of another Coxeter group 
##  with the same Coxeter matrix as <A>W</A> is changed to a Coxeter word 
##  for <A>W</A> with the same list of indices.
##  <P/>
##  For a Coxeter word <A>wd</A> the list of indices and the group are 
##  returned by <C>AsList(<A>wd</A>)</C> and 
##  <C>CoxeterGroup(<A>wd</A>)</C>, and <C>Length(<A>wd</A>)</C> is the
##  length of the list of indices (which is the Coxeter length of the
##  corresponding element only if <A>wd</A> is reduced). 
##  The property <Ref Prop="IsReducedCoxeterWord"/> says if the length of 
##  the list of indices is the Coxeter length of the corresponding element
##  (to check this, the group of the word must be in <Ref
##  Filt="CanIsLeftDescending"/>).
##  <P/>
##  Coxeter words can be multiplied, inverted and compared. A product of 
##  Coxeter words is the concatenation of the lists of indices, it is not 
##  reduced (unless the result becomes very long). Two Coxeter words are 
##  equal if they describe the same element. For this comparison the
##  group of the words must be in <Ref
##  Filt="CanIsLeftDescending"/>.
##  <Example><![CDATA[
##  gap> W := CoxeterGroup("A", 3);;
##  gap> wd := CoxeterWord(W, [3,2,1,3,2,3]);
##  <321323>
##  gap> IsReducedCoxeterWord(wd);
##  true
##  gap> w := ElementCoxeterWord(wd);
##  (1,9)(2,8)(3,7)(4,11)(5,10)(6,12)
##  gap> CoxeterWord(W, w);
##  <121321>
##  gap> CoxeterWord(W, w) = wd;
##  true
##  gap> AsList(wd); Length(wd); CoxeterGroup(wd) = W;
##  [ 3, 2, 1, 3, 2, 3 ]
##  6
##  true
##  gap> wd2 := wd * CoxeterWord(W, [3,1]);
##  <32132331>
##  gap> IsReducedCoxeterWord(wd2); Length(wd2); CoxeterLength(wd2);
##  false
##  8
##  4
##  gap> wd3 := ReducedCoxeterWord(wd2);
##  <2132>
##  gap> wd3^-1;
##  <2312>
##  gap> wd3^-1 * wd2 = One(wd2);
##  true
##  gap> # an infinite Coxeter group
##  gap> W := CoxeterGroup([[1,3,3],[3,1,3],[3,3,1]]);;   # affine A2
##  gap> wd := CoxeterWord(W, [1,2,3,1,2,3,2,1,3,2]);
##  <1231232132>
##  gap> CoxeterLength(wd);
##  10
##  gap> ReducedCoxeterWord(wd);
##  <1213121312>
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
InstallMethod(CoxeterWord, ["CanCoxeterGenerators", "IsObject"],
function(W, x)
  local l, s, i;
  if IsCoxeterWord(x) then
    if not IsIdenticalObj(W, x!.group) and 
       CoxeterMatrix(W) <> CoxeterMatrix(x!.group) then
      Error("CoxeterWord: Coxeter matrices of groups are not equal");
    fi;
    return CHEVIE_NewCoxeterWord(W, x!.word, 
             HasIsReducedCoxeterWord(x) and IsReducedCoxeterWord(x));
  elif IsList(x) and ForAll(x, IsInt) then
    if not ForAll(x, i-> i > 0 and i <= Length(CoxeterGenerators(W))) then
      Error("CoxeterWord: indices must be in [1..", 
            Length(CoxeterGenerators(W)), "]");
    fi;
    return CHEVIE_NewCoxeterWord(W, x, false);
  elif not CanIsLeftDescending(W) then
    Error("CoxeterWord: no method to find a word for an element of ", W);
  fi;
  l := [];
  s := CoxeterGenerators(W);
  i := FirstLeftDescending(W, x);
  while i <> fail do
    Add(l, i);
    x := s[i] * x;
    i := FirstLeftDescending(W, x);
  od;
  return CHEVIE_NewCoxeterWord(W, l, true);
end);

InstallOtherMethod(CoxeterWord, ["CanCoxeterGenerators", "IsList", "IsBool"],
function(W, l, red)
  local res;
  res := CoxeterWord(W, l);
  if red = true then
    SetIsReducedCoxeterWord(res, true);
  fi;
  return res;
end);

InstallOtherMethod(AsList, ["IsCoxeterWord"], wd-> wd!.word);
InstallOtherMethod(Length, ["IsCoxeterWord"], wd-> Length(wd!.word));

InstallMethod(ViewString, ["IsCoxeterWord"], function(wd)
  local l;
  l := wd!.word;
  if ForAll(l, i-> i < 10) then
    return Concatenation("<", List(l, i-> CHARS_DIGITS[i+1]), ">");
  else
    return Concatenation("<", JoinStringsWithSeparator(List(l, String), 
                                                       ","), ">");
  fi;
end);
InstallMethod(ViewObj, ["IsCoxeterWord"], function(wd)
  Print(ViewString(wd));
end);

InstallMethod(PrintString, ["IsCoxeterWord"], function(wd)
  return Concatenation("CoxeterWord(", PrintString(wd!.group), ", ", 
                       PrintString(wd!.word), ")");
end);
InstallMethod(PrintObj, ["IsCoxeterWord"], function(wd)
  Print("CoxeterWord(", wd!.group, ", ", wd!.word, ")");
end);
InstallMethod(String, ["IsCoxeterWord"], ViewString);

InstallMethod(IsReducedCoxeterWord, ["IsCoxeterWord"], function(wd)
  return Length(wd!.word) = CoxeterLength(wd!.group, 
                                          ElementCoxeterWord(wd));
end);

###########################################################################
##  
##  <#GAPDoc Label="ElementCoxeterWord">
##  <ManSection >
##  <Oper Arg="[W, ]wd" Name="ElementCoxeterWord" />
##  <Oper Arg="wd" Name="ReducedCoxeterWord" />
##  <Oper Arg="wd" Name="CoxeterLength" Label="for a Coxeter word"/>
##  <Returns>a group element, a Coxeter word, an integer</Returns>
##  <Description>
##  <Ref Oper="ElementCoxeterWord"/> returns the element of the Coxeter 
##  group <A>W</A> described by the Coxeter word <A>wd</A>. The group 
##  <A>W</A> can be any group in <Ref Filt="CanCoxeterGenerators"/> with the
##  same Coxeter matrix as the group of <A>wd</A>, if <A>W</A> is not given
##  the group of <A>wd</A> is used. For convenience <A>wd</A> can also be 
##  a list of indices (as for example in <Ref 
##  Attr="WordsClassRepresentatives"/>), in this case <A>W</A> must be 
##  given.
##  <P/>
##  <Ref Oper="ReducedCoxeterWord"/> returns the lexicographically smallest 
##  reduced Coxeter word for the same element as <A>wd</A> and <Ref 
##  Oper="CoxeterLength" Label="for a Coxeter word"/> its length. For these
##  the group of <A>wd</A> must be in <Ref Filt="CanIsLeftDescending"/>.
##  <Example><![CDATA[
##  gap> W := CoxeterGroup("A", 3);;
##  gap> wd := CoxeterWord(W, [1,2,2,3,1,3]);;
##  gap> ElementCoxeterWord(wd);
##  ()
##  gap> ReducedCoxeterWord(wd);
##  <>
##  gap> S := SymmetricGroup(4);;
##  gap> ElementCoxeterWord(S, CoxeterWord(W, [3,2,1]));
##  (1,2,3,4)
##  gap> ElementCoxeterWord(S, [3,2,1]);
##  (1,2,3,4)
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
InstallMethod(ElementCoxeterWord, ["CanCoxeterGenerators", "IsObject"],
function(W, word)
  local s, res, i;
  if IsCoxeterWord(word) then
    if not IsIdenticalObj(W, word!.group) and 
       CoxeterMatrix(W) <> CoxeterMatrix(word!.group) then
      Error("ElementCoxeterWord: Coxeter matrices of groups are not equal");
    fi;
    word := word!.word;
  fi;
  s := CoxeterGenerators(W);
  res := One(W);
  for i in word do
    res := res * s[i];
  od;
  return res;
end);
InstallOtherMethod(ElementCoxeterWord, ["IsCoxeterWord"], 
wd-> ElementCoxeterWord(wd!.group, wd));

InstallMethod(ReducedCoxeterWord, ["IsCoxeterWord"], function(wd)
  return CoxeterWord(wd!.group, ElementCoxeterWord(wd));
end);

InstallMethod(CoxeterLength, ["IsCoxeterWord"], function(wd)
  if HasIsReducedCoxeterWord(wd) and IsReducedCoxeterWord(wd) then
    return Length(wd!.word);
  fi;
  return CoxeterLength(wd!.group, ElementCoxeterWord(wd));
end);

# arithmetic and comparison
InstallMethod(\*, IsIdenticalObj, ["IsCoxeterWord", "IsCoxeterWord"], 
function(wd1, wd2)
  local res;
  res := CHEVIE_NewCoxeterWord(wd1!.group, 
                               Concatenation(wd1!.word, wd2!.word), false);
  # multiply lazily, only reduce when the word becomes long
  if Length(res!.word) > 1000 then
    res := ReducedCoxeterWord(res);
  fi;
  return res;
end);

InstallMethod(OneOp, ["IsCoxeterWord"], 
wd-> CHEVIE_NewCoxeterWord(wd!.group, [], true));

InstallMethod(InverseOp, ["IsCoxeterWord"], function(wd)
  return CHEVIE_NewCoxeterWord(wd!.group, Reversed(wd!.word), 
             HasIsReducedCoxeterWord(wd) and IsReducedCoxeterWord(wd));
end);

InstallMethod(\=, IsIdenticalObj, ["IsCoxeterWord", "IsCoxeterWord"], 
function(wd1, wd2)
  if wd1!.word = wd2!.word then
    return true;
  fi;
  return ElementCoxeterWord(wd1) = ElementCoxeterWord(wd1!.group, wd2);
end);

# compare shortlex the normal forms
InstallMethod(\<, IsIdenticalObj, ["IsCoxeterWord", "IsCoxeterWord"], 
function(wd1, wd2)
  local l1, l2;
  l1 := ReducedCoxeterWord(wd1)!.word;
  l2 := AsList(CoxeterWord(wd1!.group, ElementCoxeterWord(wd1!.group, wd2)));
  if Length(l1) <> Length(l2) then
    return Length(l1) < Length(l2);
  fi;
  return l1 < l2;
end);

###########################################################################
##  
##  <#GAPDoc Label="LongestCoxeterElement">
##  <ManSection >
##  <Attr Arg="W" Name="LongestCoxeterElement" />
##  <Attr Arg="W" Name="LongestCoxeterWord" />
##  <Returns>a group element, a Coxeter word</Returns>
##  <Description>
##  For a finite Coxeter group <A>W</A> in 
##  <Ref Filt="CanIsLeftDescending"/> these attributes return the unique 
##  element of maximal length in <A>W</A> and its reduced Coxeter word, see 
##  <Ref Oper="CoxeterWord" Label="for an element"/>. (Do not call this for an infinite group.)
##  <Example><![CDATA[
##  gap> W := CoxeterGroup([[2,-1],[-1,2]]);;
##  gap> LongestCoxeterElement(W);
##  (1,5)(2,4)(3,6)
##  gap> LongestCoxeterWord(W);
##  <121>
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
InstallMethod(LongestCoxeterElement, ["CanIsLeftDescending"],
function(W)
  local s, n, w, i;
  s := CoxeterGenerators(W);
  n := Length(s);
  w := One(W);
  i := First([1..n], j-> not IsLeftDescending(W, w, j));
  while i <> fail do
    w := s[i] * w;
    i := First([1..n], j-> not IsLeftDescending(W, w, j));
  od;
  return w;
end);

InstallMethod(LongestCoxeterWord, ["CanIsLeftDescending"],
W-> CoxeterWord(W, LongestCoxeterElement(W)) );

###########################################################################
##  
##  <#GAPDoc Label="CoxeterElements">
##  <ManSection >
##  <Oper Arg="W, l" Name="CoxeterElements" />
##  <Returns>a list of group elements</Returns>
##  <Description>
##  For a group <A>W</A> in <Ref Filt="CanIsLeftDescending"/> and a 
##  non-negative integer <A>l</A> this returns the list of elements of 
##  <A>W</A> of Coxeter length <A>l</A>. This also works for infinite 
##  Coxeter groups.
##  <Example>
##  gap> W := CoxeterGroup([[2,-1],[-1,2]]);;
##  gap> List([0..4], l-> Length(CoxeterElements(W, l)));
##  [ 1, 2, 2, 1, 0 ]
##  gap> W := CoxeterGroup([[1,0],[0,1]]);;   # infinite dihedral group
##  gap> List([0..4], l-> Length(CoxeterElements(W, l)));
##  [ 1, 2, 2, 2, 2 ]
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
InstallMethod(CoxeterElements, ["CanIsLeftDescending", "IsInt"],
function(W, l)
  local s, n, res, new, w, i, k;
  if l < 0 then
    return [];
  fi;
  s := CoxeterGenerators(W);
  n := Length(s);
  res := [One(W)];
  for k in [1..l] do
    new := [];
    for w in res do
      for i in [1..n] do
        # s_i w has length k iff s_i is not left descending for w
        if not IsLeftDescending(W, w, i) then
          AddSet(new, s[i] * w);
        fi;
      od;
    od;
    res := new;
  od;
  return res;
end);
