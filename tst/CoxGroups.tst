#  tests for finite Coxeter groups, comparing with results of CHEVIE in GAP 3
gap> START_TEST("CoxGroups.tst");
gap> ReadPackage("ReflectionGroups", "tst/gap3/coxgroups.g");
true
gap> check := function(r)
>   local W, res;
>   W := CoxeterGroup(r.cartan);
>   res := [];
>   if GeneratingReflections(W) <> r.gens then Add(res, "gens"); fi;
>   if RootsBySimples(W) <> r.roots then Add(res, "roots"); fi;
>   if CorootsBySimples(W) <> r.coroots then Add(res, "coroots"); fi;
>   if List(r.elts, w-> AsList(CoxeterWord(W, w))) <> r.words then 
>     Add(res, "words"); 
>   fi;
>   if List(r.words, w-> ElementCoxeterWord(W, w)) <> r.elts then 
>     Add(res, "elts"); 
>   fi;
>   if List(r.elts, w-> CoxeterLength(W, w)) <> List(r.words, Length) then
>     Add(res, "lengths");
>   fi;
>   if AsList(LongestCoxeterWord(W)) <> r.w0 then Add(res, "w0"); fi;
>   if List([0..4], l-> Length(CoxeterElements(W, l))) <> r.lengths then
>     Add(res, "CoxeterElements");
>   fi;
>   return res;
> end;;
gap> List(GAP3COXDATA, r-> [r.type, check(r)]);
[ [ [ "A", 4 ], [  ] ], [ [ "B", 3 ], [  ] ], [ [ "C", 3 ], [  ] ], 
  [ [ "D", 4 ], [  ] ], [ [ "G", 2 ], [  ] ], [ [ "F", 4 ], [  ] ], 
  [ [ "E", 6 ], [  ] ], [ [ "E", 7 ], [  ] ], [ [ "E", 8 ], [  ] ], 
  [ [ "H", 3 ], [  ] ], [ [ "H", 4 ], [  ] ], [ [ "I", 2, 5 ], [  ] ], 
  [ [ "I", 2, 8 ], [  ] ], [ [ "B", 2 ], [  ] ], [ [ "A", 1 ], [  ] ] ]

#  sizes
gap> List(GAP3COXDATA, r-> Size(CoxeterGroup(r.cartan)));
[ 120, 48, 48, 192, 12, 1152, 51840, 2903040, 696729600, 120, 14400, 10, 16, 
  8, 2 ]

#  reflection subgroups of E8
gap> W := CoxeterGroup(GAP3COXDATA[9].cartan);;
gap> # E7 x A1, using the highest root
gap> U := ReflectionSubgroup(W, [1, 2, 3, 4, 5, 6, 7, 120]);;
gap> Size(U); NrPositiveRoots(U);
5806080
64
gap> ForAll(Roots(U), r-> PositionRoot(W, r) <> fail);
true
gap> w := Random(U);; ElementCoxeterWord(U, CoxeterWord(U, w)) = w;
true
gap> CoxeterLength(U, w) = Length(AsList(CoxeterWord(U, w)));
true
gap> CoxeterLength(U, LongestCoxeterElement(U));
64

#  trivial group
gap> W := CoxeterGroup([]);;
gap> Size(W); Roots(W); CoxeterWord(W, ()); LongestCoxeterWord(W);
1
[  ]
<>
<>

#  Coxeter word objects
gap> W := CoxeterGroup("B", 3);; V := CoxeterGroup("C", 3);;
gap> wd := CoxeterWord(W, [1,2,1,2,3]);
<12123>
gap> IsReducedCoxeterWord(wd); CoxeterLength(wd);
true
5
gap> wd := CoxeterWord(W, [2,1,2,1,3]);; IsReducedCoxeterWord(wd);
true
gap> ReducedCoxeterWord(wd); wd = ReducedCoxeterWord(wd);
<12123>
true
gap> wd2 := wd * wd;; IsReducedCoxeterWord(wd2);
false
gap> ElementCoxeterWord(wd2) = ElementCoxeterWord(wd)^2;
true
gap> wd^-1 * wd = One(wd); wd^0;
true
<>
gap> List([0..5], i-> CoxeterLength(wd^i));
[ 0, 5, 8, 5, 0, 5 ]
gap> CoxeterGroup(wd) = W; AsList(wd);
true
[ 2, 1, 2, 1, 3 ]
gap> vd := CoxeterWord(V, wd);; CoxeterGroup(vd) = V; vd;
true
<21213>
gap> ElementCoxeterWord(V, wd) = ElementCoxeterWord(vd);
true
gap> CoxeterWord(CoxeterGroup("A", 3), wd);
Error, CoxeterWord: Coxeter matrices of groups are not equal
gap> CoxeterWord(W, [1, 4]);
Error, CoxeterWord: indices must be in [1..3]
gap> CoxeterWord(W, [2, 1], true);
<21>
gap> Set(List(Elements(W), w-> CoxeterWord(W, w))) = 
>    Set(Elements(W), w-> CoxeterWord(W, w));
true
gap> Length(Set(List(Elements(W), w-> CoxeterWord(W, w))));
48
gap> l := List([1..20], i-> CoxeterWord(W, List([1..i], j-> Random([1..3]))));;
gap> ForAll(l, x-> ForAll(l, y-> (x < y) = 
>      (CoxeterLength(x) < CoxeterLength(y) or 
>       CoxeterLength(x) = CoxeterLength(y) and 
>       AsList(ReducedCoxeterWord(x)) < AsList(ReducedCoxeterWord(y)))));
true
gap> CoxeterWord(W, [10, 1]);
Error, CoxeterWord: indices must be in [1..3]
gap> wd := CoxeterWord(CoxeterGroup("A", 11), [10, 11, 1]);
<10,11,1>
gap> Print(wd, "\n");
CoxeterWord(CoxeterGroup( "A", 11 ), [ 10, 11, 1 ])
gap> STOP_TEST("CoxGroups.tst");
