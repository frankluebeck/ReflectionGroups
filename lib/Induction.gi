############################################################################
##  
#W  Induction.gi          GAP package ReflectionGroups          Frank Lübeck
##  
##  The files Induction.g{d,i} contain functions for tables of induced 
##  characters from reflection subgroups.
##  

###########################################################################
##  
##  <#GAPDoc Label="InductionTable">
##  <ManSection >
##  <Func Arg="H, W" Name="InductionTable" />
##  <Func Arg="H, W" Name="jInductionTable" />
##  <Func Arg="H, W" Name="JInductionTable" />
##  <Filt Arg="obj" Name="IsInductionTable" Type="category"/>
##  <Attr Arg="t" Name="InductionMatrix" />
##  <Meth Arg="t" Name="Browse" Label="for induction tables" />
##  <Returns>an induction table, or a matrix</Returns>
##  <Description>
##  Let <A>W</A> be a finite reflection group whose conjugacy classes and 
##  characters are known from the data of this package and <A>H</A> a 
##  reflection subgroup of <A>W</A> (or another reflection group with known
##  type whose elements are elements of <A>W</A>). 
##  <P/>
##  <Ref Func="InductionTable"/> returns an object in the filter <Ref 
##  Filt="IsInductionTable"/> describing the decomposition of the 
##  characters of <A>W</A> induced from the irreducible characters of 
##  <A>H</A>. The attribute <Ref Attr="InductionMatrix"/> of this object 
##  is the matrix of multiplicities, its rows correspond to the 
##  irreducible characters of <A>W</A>, its columns to those of <A>H</A> 
##  (in the orderings given by <Ref Attr="CharacterParameters" Label="for 
##  reflection groups"/>); by Frobenius reciprocity the rows are the 
##  decompositions of the restrictions of the irreducible characters of
##  <A>W</A> to <A>H</A>. A <C>Display</C> of the table shows this matrix
##  with the names of the characters (see <Ref Attr="CharacterNames" 
##  Label="for reflection groups"/>); with the option <C>TeX</C> 
##  (<C>Display(</C><A>t</A><C> : TeX)</C>) &LaTeX; code for the table is 
##  printed, using the <C>TeX</C> option of <Ref Attr="CharacterNames" 
##  Label="for reflection groups"/>. If the <Package>Browse</Package> 
##  package is loaded, <C>Browse(</C><A>t</A><C>)</C> shows the table in 
##  an interactive window (with scrolling, searching and so on). The 
##  classes of <A>H</A> are fused 
##  into those of <A>W</A> with <C>PositionConjugacyClass</C> from the 
##  <Package>CCTab</Package> package.
##  <P/>
##  <Ref Func="jInductionTable"/> returns the corresponding table for the
##  <M>j</M>-induction (or Macdonald-Lusztig-Spaltenstein induction) of 
##  characters, see <Cite Key="GP00" Where="5.2"/>: the <M>j</M>-induced 
##  character of <M>\chi</M> is the sum of the irreducible constituents 
##  (with multiplicities) of the induced character of <M>\chi</M> which 
##  have the same <M>b</M>-value (see <Ref Attr="LowestPowerFakeDegrees"/>)
##  as <M>\chi</M>.
##  <P/>
##  Similarly, <Ref Func="JInductionTable"/> returns the table for the 
##  <M>J</M>-induction, see <Cite Key="Lus85" Where="p. 78"/>, which uses the
##  <M>a</M>-values (see <Ref Attr="LowestPowerGenericDegrees"/>) instead 
##  of the <M>b</M>-values.
##  <Example><![CDATA[
##  gap> W := CoxeterGroup("G", 2);;
##  gap> H := ReflectionSubgroup(W, [2, 4]);;
##  gap> t := InductionTable(H, W);
##  <induction table from ~A2 to G2>
##  gap> InductionMatrix(t);
##  [ [ 0, 0, 1 ], [ 1, 0, 0 ], [ 0, 0, 1 ], [ 1, 0, 0 ], [ 0, 1, 0 ], 
##    [ 0, 1, 0 ] ]
##  gap> Display(t);
##  Induction from ~A2 to G2
##             |111 21 3
##  --------------------
##  phi{1,0}   |  .  . 1
##  phi{1,6}   |  1  . .
##  phi{1,3}'  |  .  . 1
##  phi{1,3}'' |  1  . .
##  phi{2,1}   |  .  1 .
##  phi{2,2}   |  .  1 .
##  gap> W := CoxeterGroup("D", 4);;
##  gap> H := ReflectionSubgroup(W, [1, 3]);;
##  gap> Display(jInductionTable(H, W));
##  j-Induction from A2 to D4
##        |111 21 3
##  ---------------
##  11+   |  .  . .
##  11-   |  .  . .
##  1.111 |  .  . .
##  .1111 |  .  . .
##  11.2  |  .  . .
##  1.21  |  1  . .
##  .211  |  .  . .
##  2+    |  .  . .
##  2-    |  .  . .
##  .22   |  .  . .
##  1.3   |  .  1 .
##  .31   |  .  . .
##  .4    |  .  . 1
##  gap> Display(JInductionTable(H, W));
##  J-Induction from A2 to D4
##        |111 21 3
##  ---------------
##  11+   |  .  . .
##  11-   |  .  . .
##  1.111 |  .  . .
##  .1111 |  .  . .
##  11.2  |  1  . .
##  1.21  |  1  . .
##  .211  |  .  . .
##  2+    |  .  . .
##  2-    |  .  . .
##  .22   |  .  . .
##  1.3   |  .  1 .
##  .31   |  .  . .
##  .4    |  .  . 1
##  gap> Print(jInductionTable(H, W), "\n");
##  jInductionTable(ReflectionSubgroup( CoxeterGroup( "D", 4 ), 
##  [ 1, 3 ] ), CoxeterGroup( "D", 4 ))
##  gap> W := CoxeterGroup("B", 2);;
##  gap> Display(InductionTable(ReflectionSubgroup(W, [1]), W) : TeX);
##  Induction from $\tilde A_1$ to $B_2$
##  $$\begin{array}{l|cc}
##   & 11 & 2\\
##  \hline
##  11. & . & 1\\
##  1.1 & 1 & 1\\
##  .11 & 1 & .\\
##  2. & . & 1\\
##  .2 & 1 & .\\
##  \end{array}$$
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
# the matrix of scalar products of restricted characters of W with the
# irreducible characters of H
BindGlobal("CHEVIE_InductionMatrix", function(H, W)
  local tH, tW, fus, irrH, irrW, sizes;
  tH := CHEVIE_DataCharacterTable(H);
  tW := CHEVIE_DataCharacterTable(W);
  fus := List(CHEVIE_DataConjugacyClasses(H), 
              c-> CHEVIE_PositionClass(W, Representative(c)));
  irrH := List(Irr(tH), ValuesOfClassFunction);
  irrW := List(Irr(tW), ValuesOfClassFunction);
  sizes := SizesConjugacyClasses(tH);
  # restrictions of the characters of W times the (conjugate) characters
  # of H weighted by the class sizes
  return List(irrW, chi-> chi{fus}) * 
         TransposedMat(List(irrH, psi-> List([1..Length(fus)], 
                      k-> sizes[k] * ComplexConjugate(psi[k])))) / Size(H);
end);

BindGlobal("CHEVIE_InductionTableObject", function(H, W, what, m)
  local t;
  t := Objectify(InductionTableType, rec(subgroup := H, group := W, 
                                         what := what));
  SetInductionMatrix(t, m);
  return t;
end);

InstallGlobalFunction(InductionTable, function(H, W)
  return CHEVIE_InductionTableObject(H, W, "Induction", 
                                     CHEVIE_InductionMatrix(H, W));
end);

InstallGlobalFunction(jInductionTable, function(H, W)
  local m, bH, bW, i, j;
  m := CHEVIE_InductionMatrix(H, W);
  bH := LowestPowerFakeDegrees(H);
  bW := LowestPowerFakeDegrees(W);
  for i in [1..Length(bW)] do
    for j in [1..Length(bH)] do
      if bW[i] <> bH[j] then
        m[i][j] := 0;
      fi;
    od;
  od;
  return CHEVIE_InductionTableObject(H, W, "j-Induction", m);
end);

InstallGlobalFunction(JInductionTable, function(H, W)
  local m, aH, aW, i, j;
  m := CHEVIE_InductionMatrix(H, W);
  aH := LowestPowerGenericDegrees(H);
  aW := LowestPowerGenericDegrees(W);
  for i in [1..Length(aW)] do
    for j in [1..Length(aH)] do
      if aW[i] <> aH[j] then
        m[i][j] := 0;
      fi;
    od;
  od;
  return CHEVIE_InductionTableObject(H, W, "J-Induction", m);
end);

InstallMethod(ViewString, "for induction tables", [IsInductionTable],
function(t)
  return Concatenation("<", ReplacedString(t!.what, "Induction", 
                       "induction"), " table from ", 
                       ReflectionName(t!.subgroup), " to ", 
                       ReflectionName(t!.group), ">");
end);

InstallMethod(ViewObj, "for induction tables", [IsInductionTable],
function(t)
  Print(ViewString(t));
end);

InstallMethod(PrintObj, "for induction tables", [IsInductionTable],
function(t)
  local f;
  f := rec(("Induction") := "InductionTable", 
           ("j-Induction") := "jInductionTable",
           ("J-Induction") := "JInductionTable").(t!.what);
  Print(f, "(", t!.subgroup, ", ", t!.group, ")");
end);

InstallMethod(Display, "for induction tables", [IsInductionTable],
function(t)
  local m, rows, cols, entries, wr, wc, line, i, j;
  m := InductionMatrix(t);
  entries := List(m, r-> List(r, function(a)
    if IsZero(a) then
      return ".";
    else
      return String(a);
    fi;
  end));
  if ValueOption("TeX") = true then
    # a LaTeX array with the TeX names of the characters
    rows := CharacterNames(t!.group : TeX);
    cols := CharacterNames(t!.subgroup : TeX);
    Print(t!.what, " from $", ReflectionName(t!.subgroup : TeX), 
          "$ to $", ReflectionName(t!.group : TeX), "$\n");
    Print("$$\\begin{array}{l|", Concatenation(List(cols, a-> "c")), 
          "}\n");
    Print(" & ", JoinStringsWithSeparator(cols, " & "), "\\\\\n\\hline\n");
    for i in [1..Length(rows)] do
      Print(rows[i], " & ", JoinStringsWithSeparator(entries[i], " & "), 
            "\\\\\n");
    od;
    Print("\\end{array}$$\n");
    return;
  fi;
  rows := CharacterNames(t!.group);
  cols := CharacterNames(t!.subgroup);
  wr := Maximum(List(rows, Length));
  wc := List([1..Length(cols)], j-> Maximum(Concatenation([Length(cols[j])],
                                    List(entries, r-> Length(r[j])))));
  Print(t!.what, " from ", ReflectionName(t!.subgroup), " to ", 
        ReflectionName(t!.group), "\n");
  line := Concatenation(String("", -wr), " |", 
          JoinStringsWithSeparator(List([1..Length(cols)], 
                         j-> String(cols[j], wc[j])), " "));
  Print(line, "\n", ListWithIdenticalEntries(Length(line), '-'), "\n");
  for i in [1..Length(rows)] do
    Print(String(rows[i], -wr), " |", 
          JoinStringsWithSeparator(List([1..Length(cols)], 
                         j-> String(entries[i][j], wc[j])), " "), "\n");
  od;
end);
