#  tests for character tables of Iwahori-Hecke algebras
gap> START_TEST("Hecke.tst");

#  compare with CHEVIE in GAP 3 (tables and class polynomials of 
#  random elements, numeric parameters)
gap> ReadPackage("ReflectionGroups", "tst/gap3/hecke.g");
true
gap> Filtered(GAP3HECKEDATA, function(r)
>   local W, t;
>   W := CallFuncList(CoxeterGroup, r.args);
>   if r.sqrt = [] then 
>     t := HeckeCharacterTable(W, r.para); 
>   else 
>     t := HeckeCharacterTable(W, r.para, r.sqrt);
>   fi;
>   return List(Irr(t), ValuesOfClassFunction) <> r.irr or
>     List(r.words, w-> HeckeClassPolynomials(W, r.para, w)) <> r.cp;
> end);
[  ]

#  specialization q = 1 gives the character table of the group
gap> q := Indeterminate(Rationals, "q");; x := Indeterminate(Rationals, "x");;
gap> val1 := function(v) 
>   if IsRationalFunction(v) then return Value(v, 1); else return v; fi;
> end;;
gap> ForAll([["A",5], ["B",4], ["D",5], ["F",4], ["E",6], 
>            ["I",2,7], ["A",2,"D",4]], function(a)
>   local W, t;
>   W := CallFuncList(CoxeterGroup, a);
>   t := HeckeCharacterTable(W, q);
>   return List(Irr(t), c-> List(ValuesOfClassFunction(c), val1)) = 
>          List(Irr(CharacterTable(W)), ValuesOfClassFunction);
> end);
true
gap> ForAll([["G",2], ["I",2,8], ["H",3], ["B",3]], function(a)
>   local W, n, t;
>   W := CallFuncList(CoxeterGroup, a);
>   n := Length(CoxeterGenerators(W));
>   t := HeckeCharacterTable(W, x^2, List([1..n], i-> x));
>   return List(Irr(t), c-> List(ValuesOfClassFunction(c), val1)) = 
>          List(Irr(CharacterTable(W)), ValuesOfClassFunction);
> end);
true

#  values on elements given as words or elements
gap> W := CoxeterGroup("D", 4);;
gap> w := LongestCoxeterElement(W);;
gap> HeckeCharacterValues(W, q, w) = 
>    HeckeCharacterValues(W, q, CoxeterWord(W, w));
true
gap> HeckeCharacterValues(W, q, w)[PositionId(W)] = q^12;
true

#  missing square roots (G2 with equal parameters needs none)
gap> HeckeCharacterTable(CoxeterGroup("G", 2), q);
CharacterTable( "H(G2)" )
gap> HeckeCharacterTable(CoxeterGroup("G", 2), [q, q+1]);
Error, need square roots of the parameters

#  tables are cached, parameters are stored as attributes
gap> W := CoxeterGroup("B", 3);;
gap> t1 := HeckeCharacterTable(W, [x^2, q, q], [x]);;
gap> IsIdenticalObj(t1, HeckeCharacterTable(W, [x^2, q, q], [x]));
true
gap> IsIdenticalObj(t1, HeckeCharacterTable(W, q));
false
gap> HeckeCharacterTableParameters(t1);
[ [ x^2, -1 ], [ q, -1 ], [ q, -1 ] ]
gap> HeckeCharacterTableRootParameters(t1);
[ x ]
gap> STOP_TEST("Hecke.tst", 0);
