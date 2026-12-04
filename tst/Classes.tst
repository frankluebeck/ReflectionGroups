#  tests for classes and characters
gap> START_TEST("Classes.tst");

#  compare with CHEVIE in GAP 3 (classical series)
gap> ReadPackage("ReflectionGroups", "tst/gap3/chars.g");
true
gap> cmp := function(r)
>   local W, bad, f;
>   if IsString(r.args[1]) then 
>     W := CallFuncList(CoxeterGroup, r.args);
>   else
>     W := CallFuncList(ComplexReflectionGroup, r.args);
>   fi;
>   bad := [];
>   if WordsClassRepresentatives(W) <> r.classtext then Add(bad, "words"); fi;
>   if List(ClassParameters(W), x-> x[1]) <> r.classparams then 
>     Add(bad, "classparams"); 
>   fi;
>   if ClassNames(W : TeX) <> r.classnames then Add(bad, "classnames"); fi;
>   if List(CharacterParameters(W), x-> x[1]) <> r.charparams then 
>     Add(bad, "charparams"); 
>   fi;
>   if CharacterNames(W : TeX) <> r.charnames then Add(bad, "charnames"); fi;
>   if PositionsExteriorPowersReflection(W) <> r.extRefl then 
>     Add(bad, "extRefl"); 
>   fi;
>   if IsBound(r.b) and LowestPowerFakeDegrees(W) <> r.b then Add(bad, "b"); fi;
>   if IsBound(r.B) and HighestPowerFakeDegrees(W) <> r.B then Add(bad, "B"); fi;
>   if IsBound(r.a) and HasLowestPowerGenericDegrees(W) and 
>      LowestPowerGenericDegrees(W) <> r.a then Add(bad, "a"); fi;
>   if r.args[2] = 1 or r.args[1] in ["A", "B", "D", "I"] then
>     if List(Irr(CharacterTable(W)), ValuesOfClassFunction) <> r.irr then
>       Add(bad, "irr");
>     fi;
>     if PositionId(W) <> r.positionId then Add(bad, "positionId"); fi;
>     if PositionDet(W) <> r.positionDet then Add(bad, "positionDet"); fi;
>   fi;
>   return bad;
> end;;
gap> Filtered(List(GAP3CHARDATA, r-> [r.args, cmp(r)]), a-> a[2] <> []);
[  ]

#  (I2(6) is recognized as G2, as in GAP 3)
gap> W := CoxeterGroup("I", 2, 6);; CharacterNames(W);
[ "phi{1,0}", "phi{1,6}", "phi{1,3}'", "phi{1,3}''", "phi{2,1}", "phi{2,2}" ]

#  compare the tables with tables computed by GAP for the same groups
gap> checktbl := function(W)
>     local t, G, tG, cls, reps, pos, irr, irrG, refl, ok;
>     t := CharacterTable(W);
>     G := Group(GeneratorsOfGroup(W));
>     tG := CharacterTable(G);
>     cls := ConjugacyClasses(tG);
>     reps := List(ConjugacyClasses(W), Representative);
>     pos := List(reps, r-> PositionProperty(cls, c-> r in c));
>     if Set(pos) <> [1..Length(cls)] then return "classes"; fi;
>     if List(ConjugacyClasses(W), Size) <> List(cls{pos}, Size) then return "sizes"; fi;
>     irr := Set(List(Irr(t), ValuesOfClassFunction));
>     irrG := Set(List(Irr(tG), x-> ValuesOfClassFunction(x){pos}));
>     if irr <> irrG then return "irr"; fi;
>     # the reflection character
>     if CanGeneratingRoots(W) and Length(ReflectionType(W)) = 1 then
>       refl := List(reps, r-> TraceMat(ReflectionRepresentationMatrix(W, r))) - (LieRank(W) - SemisimpleRank(W));
>       if ValuesOfClassFunction(Irr(t)[PositionsExteriorPowersReflection(W)[2]]) <> refl then return "refl"; fi;
>     fi;
>     if ValuesOfClassFunction(Irr(t)[PositionId(W)]) <> List(reps, r-> 1) then return "id"; fi;
>     return true;
> end;;
gap> List([["A",4],["B",4],["C",3],["D",4],["D",5],["G",2],["F",4],["H",3],
>          ["I",2,5],["I",2,8],["A",2,"B",2]], a-> 
>      checktbl(CallFuncList(CoxeterGroup, a)));
[ true, true, true, true, true, true, true, true, true, true, true ]
gap> List([[4],[5],[8],[12],[13],[24],[25],[3,1,2],[3,1,3],[4,1,2]], a->
>      checktbl(CallFuncList(ComplexReflectionGroup, a)));
[ true, true, true, true, true, true, true, true, true, true ]

#  reflection subgroups get the data of their types
gap> W := CoxeterGroup("F", 4);;
gap> U := ReflectionSubgroup(W, [1, 2, 16]);;
gap> ReflectionName(U); checktbl(U);
"A3"
true
gap> U := ReflectionSubgroup(W, [3, 4]);; ClassNames(U);
[ "111", "21", "3" ]

#  G(p,q,r) with q > 1, compare with CHEVIE in GAP 3
gap> ReadPackage("ReflectionGroups", "tst/gap3/impchars.g");
true
gap> List(GAP3IMPDATA, r-> List(Irr(CharacterTable(CallFuncList(
>     ComplexReflectionGroup, r.args))), ValuesOfClassFunction) = r.irr);
[ true, true, true, true, true, true, true, true, true, true, true, true ]
gap> W := ComplexReflectionGroup(4, 2, 2);;
gap> ClassNames(W);
[ "", "1", "z", "1z", "zz", "zzz", "2", "2z", "3", "3z" ]

#  The table for G(8,4,2) in GAP 3 is wrong (a row of norm 2), compare with
#  tables computed by GAP for some groups
gap> List([[8,4,2],[10,5,2],[12,4,2],[8,2,3],[6,6,5]], a->
>      checktbl(CallFuncList(ComplexReflectionGroup, a)));
[ true, true, true, true, true ]

#  the option TeX does not change the stored names
gap> W := CoxeterGroup("G", 2);;
gap> ClassNames(W : TeX)[2]; ClassNames(W)[2]; ClassNames(W : TeX)[2];
"\\tilde A_1"
"~A1"
"\\tilde A_1"
gap> CharacterNames(W)[3]; CharacterNames(W : TeX)[3]; CharacterNames(W)[3];
"phi{1,3}'"
"\\phi_{1,3}'"
"phi{1,3}'"
gap> STOP_TEST("Classes.tst");
