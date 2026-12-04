#  tests for symmetric groups and Weyl groups of type B and D in their
#  natural permutation representations
gap> START_TEST("NatRep.tst");

#  compare lengths, descent sets and words with a breadth first search
gap> bfs := function(W)
>   local gens, len, layer, l, new, x, s, y;
>   gens := CoxeterGenerators(W); 
>   len := NewDictionary((), true); 
>   AddDictionary(len, One(W), 0);
>   layer := [One(W)]; 
>   l := 0;
>   while layer <> [] do
>     l := l+1; 
>     new := [];
>     for x in layer do 
>       for s in gens do 
>         y := x*s; 
>         if LookupDictionary(len, y) = fail then 
>           AddDictionary(len, y, l); 
>           Add(new, y); 
>         fi; 
>       od; 
>     od;
>     layer := new;
>   od;
>   return len;
> end;;
gap> check := function(W)
>   local len, n, gens;
>   len := bfs(W); 
>   gens := CoxeterGenerators(W);
>   n := Length(gens);
>   return ForAll(AsList(W), x-> 
>     CoxeterLength(W, x) = LookupDictionary(len, x) and
>     LeftDescentSet(W, x) = Filtered([1..n], i-> 
>         LookupDictionary(len, gens[i]*x) < LookupDictionary(len, x)) and
>     ElementCoxeterWord(W, CoxeterWord(W, x)) = x);
> end;;
gap> ForAll([SymmetricGroup(5), SymmetricGroup([2,4,7,9]), NaturalWeylB(2), 
>            NaturalWeylB(3), NaturalWeylB(4), NaturalWeylD(2), 
>            NaturalWeylD(3), NaturalWeylD(4), 
>            ReflectionSubgroupByElements(SymmetricGroup(6), 
>                                         [(1,3),(3,5),(2,6)])], check);
true

#  types and character tables (compared with tables computed by GAP)
gap> tbltest := function(W)
>   return TransformingPermutationsCharacterTables(CharacterTable(W), 
>            CharacterTable(Group(GeneratorsOfGroup(W)))) <> fail;
> end;;
gap> L := [SymmetricGroup(5), NaturalWeylB(3), NaturalWeylB(4), 
>          NaturalWeylD(4), NaturalWeylD(5)];;
gap> List(L, ReflectionName);
[ "A4", "B3", "B4", "D4", "D5" ]
gap> ForAll(L, tbltest);
true
gap> Print(NaturalWeylD(4), "\n");
NaturalWeylD( 4 )

#  GAP's own classes and tables for natural symmetric groups, the package
#  functions use the data ordering internally
gap> S := SymmetricGroup(4);;
gap> Identifier(CharacterTable(S)) <> "W(A3)";
true
gap> A := CoxeterGroup("A", 3);;
gap> InductionMatrix(InductionTable(ReflectionSubgroup(S, [1, 3]), S)) = 
>    InductionMatrix(InductionTable(ReflectionSubgroup(A, [1, 3]), A));
true
gap> [PositionId(S), PositionDet(S)] = [PositionId(A), PositionDet(A)];
true
gap> q := Indeterminate(Rationals, "q");;
gap> w := (1,4,2,3);;
gap> HeckeClassPolynomials(S, q, w) = 
>    HeckeClassPolynomials(A, q, CoxeterWord(S, w));
true
gap> STOP_TEST("NatRep.tst", 0);
