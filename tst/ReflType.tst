#  tests for reflection types
gap> START_TEST("ReflType.tst");

#  recognition of finite types, compare with CHEVIE in GAP 3
gap> ReadPackage("ReflectionGroups", "tst/gap3/types.g");
true
gap> f := function(x) 
>   local c, b; 
>   if IsBound(x.cartanType) then c := x.cartanType; else c := 0; fi; 
>   if IsBound(x.bond) then b := x.bond; else b := 0; fi; 
>   return [x.series, x.indices, c, b]; 
> end;;
gap> Filtered(GAP3TYPEDATA, r-> List(ReflectionTypeCartanMatrix(r[1]), f) 
>                               <> r[2]);
[  ]

#  recognition of affine types, all permutations of nodes for small rank
gap> check := function(series, rank)
>   local C0, res, C, tt, p;
>   C0 := AffineCartanMatrix(CartanMatrix(series, rank));
>   res := [];
>   for p in SymmetricGroup(Length(C0)) do 
>     C := List(Permuted(C0, p), r-> Permuted(r, p)); 
>     tt := ReflectionTypeCartanMatrix(C);
>     if tt = fail then 
>       AddSet(res, fail); 
>     else 
>       AddSet(res, ReflectionName(tt)); 
>       if CoxeterMatrixCartanMatrix(CartanMatrix(tt[1])) <> 
>          CoxeterMatrixCartanMatrix(C){tt[1].indices}{tt[1].indices} then 
>         AddSet(res, "BAD"); 
>       fi;
>     fi;
>   od;
>   return res;
> end;;
gap> List([["A",1],["A",2],["A",3],["A",4],["B",2],["C",2],["B",3],["C",3],
>          ["B",4],["C",4],["D",4],["F",4],["G",2]], a-> check(a[1], a[2]));
[ [ "Aff(A1)" ], [ "Aff(A2)" ], [ "Aff(A3)" ], [ "Aff(A4)" ], [ "Aff(C2)" ], 
  [ "Aff(C2)" ], [ "Aff(B3)" ], [ "Aff(C3)" ], [ "Aff(B4)" ], [ "Aff(C4)" ], 
  [ "Aff(D4)" ], [ "Aff(F4)" ], [ "Aff(G2)" ] ]
gap> List([["D",5],["D",6],["E",6],["E",7],["E",8]], a-> 
>   ReflectionName(ReflectionTypeCartanMatrix(AffineCartanMatrix(
>        CartanMatrix(a[1], a[2])))));
[ "Aff(D5)", "Aff(D6)", "Aff(E6)", "Aff(E7)", "Aff(E8)" ]
gap> ReflectionTypeCartanMatrix(AffineCartanMatrix(CartanMatrix("E",8)))[1]
>      .indices;
[ 1, 2, 3, 4, 5, 6, 7, 8, 9 ]

#  not finite or affine
gap> ReflectionTypeCartanMatrix(CartanMatrixCoxeterMatrix([[1,5,2,2],
>   [5,1,3,2],[2,3,1,4],[2,2,4,1]]));
fail
gap> W := CoxeterGroup([[1,5,2,2],[5,1,3,2],[2,3,1,4],[2,2,4,1]]);
<Coxeter group with 4 generators>
gap> ReflectionType(W);
fail
gap> ReflectionName(W);
fail

#  groups and names
gap> W := CoxeterGroup("A", 3, "C", 2, "Fsym", 4);
<Coxeter group of type A3xC2xFsym4>
gap> Print(W, "\n");
CoxeterGroup( "A", 3, "C", 2, "Fsym", 4 )
gap> ReflectionName(W : TeX);
"A_3\\times C_2\\times F_{\\hbox{sym}4}"
gap> W := CoxeterGroup("C", 3, "B", 3, "Bsym", 3, "I", 2, 10, "Isym", 2, 10);
<Coxeter group of type C3xB3xBsym3xI2(10)xIsym2(10)>
gap> PrintDiagram(W);
C3 1 >=> 2 - 3
B3 4 <=< 5 - 6
Bsym3 7 = 8 - 9
I2(10) 10 >10> 11
Isym2(10) 12 -10- 13
gap> Size(W) = Product(ReflectionDegrees(W));
true
gap> W := CoxeterGroup("E", 8);; ReflectionDegrees(W);
[ 2, 8, 12, 14, 18, 20, 24, 30 ]
gap> W := CoxeterGroup([]);; ReflectionType(W); ReflectionName(W);
[  ]
"A0"

#  reflection subgroups get their own type
gap> W := CoxeterGroup("E", 8);;
gap> U := ReflectionSubgroup(W, [1, 2, 3, 4, 5, 6, 7, 120]);;
gap> ReflectionName(U);
"E7xA1"
gap> W := CoxeterGroup("F", 4);;
gap> U := ReflectionSubgroup(W, [1, 2, 16]);; ReflectionName(U);
"A3"
gap> ReflectionName(ReflectionSubgroup(W, [3, 4]));
"~A2"
gap> ReflectionName(ReflectionSubgroup(W, [1, 2, 3]));
"B3"
gap> W := CoxeterGroup("G", 2);;
gap> ReflectionName(ReflectionSubgroup(W, [2, 4]));
"~A2"
gap> ReflectionName(ReflectionSubgroup(W, [1, 5]));
"A2"

#  infinite groups in matrix representation
gap> W := CoxeterGroup(AffineCartanMatrix(CartanMatrix("B", 3)));
<Coxeter group of type Aff(B3)>
gap> Size(CoxeterGroupAsStandardReflectionGroup(CartanMatrix("H",4)));
14400

#  B2 = C2 subsystems in components of type B_l or C_l
gap> W := CoxeterGroup("B", 4, "C", 3, "F", 4);;
gap> List([[1,2],[2,1],[1,7],[2,3],[5,6],[6,5],[5,13],[10,11]], J->
>      ReflectionName(ReflectionSubgroup(W, J)));
[ "B2", "B2", "~A1x~A1", "A2", "C2", "C2", "A1xA1", "~A2" ]
gap> STOP_TEST("ReflType.tst");
