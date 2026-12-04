#  tests for reflection cosets
gap> START_TEST("ReflCoset.tst");

#  compare with CHEVIE in GAP 3
gap> ReadPackage("ReflectionGroups", "tst/gap3/cosets.g");
true
gap> cmp := function(r)
>   local W, WF, bad;
>   W := CallFuncList(CoxeterGroup, r.args); 
>   WF := ReflectionCoset(W, r.perm);
>   bad := [];
>   if ReducedRepresentative(WF) <> r.phi then Add(bad, "phi"); fi;
>   if CosetRepresentativeMatrix(WF) <> r.F0 then Add(bad, "F0"); fi;
>   if List(ReflectionType(WF), t-> rec(orbit := List(t.orbit, x-> 
>        rec(series := x.series, indices := x.indices)), twist := t.twist)) 
>      <> r.type then 
>     Add(bad, "type"); 
>   fi;
>   if ReflectionName(WF) <> r.name then Add(bad, "name"); fi;
>   if WordsClassRepresentatives(WF) <> r.classtext then Add(bad, "words"); fi;
>   if ClassNames(WF : TeX) <> r.classnames then Add(bad, "classnames"); fi;
>   if ClassParameters(WF) <> r.classparams then Add(bad, "classparams"); fi;
>   if List(ConjugacyClasses(WF), Size) <> r.classes then Add(bad, "classes"); fi;
>   if CharacterParameters(WF) <> r.charparams then Add(bad, "charparams"); fi;
>   if CharacterNames(WF : TeX) <> r.charnames then Add(bad, "charnames"); fi;
>   if List(Irr(CharacterTable(WF)), ValuesOfClassFunction) <> r.irr then 
>     Add(bad, "irr"); 
>   fi;
>   if PhiFactors(WF) <> r.phifactors then Add(bad, "phifactors"); fi;
>   return bad;
> end;;
gap> Filtered(List(GAP3COSETDATA, r-> [r.args, r.perm, cmp(r)]), 
>             x-> x[3] <> []);
[ [ [ "A", 2, "A", 2 ], (1,4)(2,3), [ "name" ] ] ]

#  (GAP 3 appends labels to the name)
gap> ReflectionName(ReflectionCoset(CoxeterGroup("A", 2, "A", 2), (1,4)(2,3)));
"(A2xA2)"

#  independent checks
gap> checkcoset := function(WF)
>     local W, phi, Wt, cls, reps, sz, irr, n;
>     W := ReflectionGroup(WF); phi := ReducedRepresentative(WF);
>     Wt := ClosureGroup(W, phi);
>     cls := ConjugacyClasses(WF); reps := List(cls, Representative);
>     if ForAny(reps, r-> not r in RightCoset(W, phi)) then return "not in coset"; fi;
>     if ForAny([1..Length(reps)], i-> ForAny([i+1..Length(reps)], j-> IsConjugate(Wt, reps[i], reps[j]))) then return "conjugate reps"; fi;
>     sz := List(reps, r-> Size(W)/Size(Centralizer(W, r)));
>     if sz <> List(cls, Size) or Sum(sz) <> Size(W) then return "sizes"; fi;
>     irr := List(Irr(CharacterTable(WF)), ValuesOfClassFunction); n := Size(W);
>     if irr * DiagonalMat(sz) * ComplexConjugate(TransposedMat(irr)) <> n*IdentityMat(Length(irr)) then return "orth"; fi;
>     return true;
> end;;
gap> List([[["A",6],(1,6)(2,5)(3,4)], [["D",4],(1,2,4)], [["D",6],(1,2)], 
>          [["E",6],(1,6)(3,5)], [["Fsym",4],(1,4)(2,3)], [["Gsym",2],(1,2)], 
>          [["I",2,7],(1,2)], [["A",3,"A",3],(1,4)(2,5)(3,6)], 
>          [["B",2,"B",2,"B",2],(1,3,5)(2,4,6)], [["A",2,"D",4],(1,2)(3,4,6)]],
>      c-> checkcoset(ReflectionCoset(CallFuncList(CoxeterGroup, c[1]), 
>                                     c[2])));
[ true, true, true, true, true, true, true, true, true, true ]

#  a non-semisimple case
gap> W := CoxeterGroupPermutingRoots([[1,-1,0],[0,1,-1]], 
>                                    [[1,-1,0],[0,1,-1]]);;
gap> WF := ReflectionCoset(W, -PermutationMat((1,3), 3));
<reflection coset of type 2A2>
gap> ReflectionDegrees(WF); PhiFactors(WF); checkcoset(WF);
[ 1, 2, 3 ]
[ -1, 1, -1 ]
true

#  errors
gap> ReflectionCoset(CoxeterGroup("A", 2), [[1,0],[1,1]]);
Error, ReflectionCoset: the matrix must normalize the roots
gap> STOP_TEST("ReflCoset.tst");
