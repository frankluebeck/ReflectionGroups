gap> mat := IdentityMat(5);;
gap> IsCoxeterMatrix(mat);
true
gap> mat[3][3] := 2;;
gap> IsCoxeterMatrix(mat);
false
gap> mat[3][3] := 1;;
gap> mat[1][2] := 1;;
gap> IsCoxeterMatrix(mat);
false
gap> mat[2][1] := 1;;
gap> IsCoxeterMatrix(mat);
false
gap> mat[1][2] := 3;; mat[2][1] := 2;;
gap> IsCoxeterMatrix(mat);
false
gap> mat[2][1] := 3;;
gap> IsCoxeterMatrix(mat);
true
gap> IsCartanMatrix([[2,1],[-1,2]]);
false
gap> IsCartanMatrix([[2,-2],[-1,2]]);
true
gap> IsCartanMatrix([[2,-1],[-1,1]]);
false
gap> IsCartanMatrix([[2,0],[0,1]]);
false
gap> IsCartanMatrix([[2,0],[E(5)^2,1]]);
false
gap> IsCartanMatrix([[2,0],[E(5)^2+E(5)^3,1]]);
false
gap> IsCartanMatrix([[2,-1],[E(5)^2,1]]);
false
gap> IsCartanMatrix([[2,-1],[E(5)^2+E(5)^3,1]]);
false
gap> List([2..12], m-> IsCartanMatrix([[2,-1],
>          [-4*RealPart(ComplexNumber(E(2*m)))^2,2]]));
[ false, true, true, true, true, true, true, true, true, true, true ]
gap> CartanMatrixCoxeterMatrix([[1,5],[5,1]],0);
[ [ 2, E(5)^2+E(5)^3 ], [ E(5)^2+E(5)^3, 2 ] ]
gap> CoxeterMatrixCartanMatrix(last);
[ [ 1, 5 ], [ 5, 1 ] ]
gap> CartanMatrixCoxeterMatrix([[1,7],[7,1]],0);
[ [ 2, E(7)^3+E(7)^4 ], [ E(7)^3+E(7)^4, 2 ] ]
gap> CoxeterMatrixCartanMatrix(last);
[ [ 1, 7 ], [ 7, 1 ] ]
gap> CartanMatrixCoxeterMatrix([[1,11],[11,1]],0);
[ [ 2, E(11)^5+E(11)^6 ], [ E(11)^5+E(11)^6, 2 ] ]
gap> CoxeterMatrixCartanMatrix(last);
[ [ 1, 11 ], [ 11, 1 ] ]
gap> CartanMatrixCoxeterMatrix([[1,22],[22,1]],0);
[ [ 2, E(44)^23-E(44)^43 ], [ E(44)^23-E(44)^43, 2 ] ]
gap> CoxeterMatrixCartanMatrix(last);
[ [ 1, 22 ], [ 22, 1 ] ]
gap> cox := [[1,5],[5,1]];;
gap> car := CartanMatrixCoxeterMatrix(cox);
[ [ 2, E(5)^2+E(5)^3 ], [ E(5)^2+E(5)^3, 2 ] ]
gap> CoxeterMatrixCartanMatrix(car);
[ [ 1, 5 ], [ 5, 1 ] ]
gap> cox := [[1,4],[4,1]];;
gap> car := CartanMatrixCoxeterMatrix(cox);
[ [ 2, -1 ], [ -2, 2 ] ]
gap> CoxeterMatrixCartanMatrix(car);
[ [ 1, 4 ], [ 4, 1 ] ]
gap> car := CartanMatrixCoxeterMatrix(cox, "sym");
[ [ 2, -E(8)+E(8)^3 ], [ -E(8)+E(8)^3, 2 ] ]
gap> CoxeterMatrixCartanMatrix(car);
[ [ 1, 4 ], [ 4, 1 ] ]
gap> coxmat := [[1,3,3],[3,1,5],[3,5,1]];
[ [ 1, 3, 3 ], [ 3, 1, 5 ], [ 3, 5, 1 ] ]
gap> carmat := CartanMatrixCoxeterMatrix(coxmat);
[ [ 2, -1, -1 ], [ -1, 2, E(5)^2+E(5)^3 ], [ -1, E(5)^2+E(5)^3, 2 ] ]
gap> g1 := CoxeterGroupAsStandardReflectionGroup(coxmat);
<Coxeter group with 3 generators>
gap> g2 := CoxeterGroupAsStandardReflectionGroup(carmat);
<Coxeter group with 3 generators>
gap> g1 = g2;
true
gap> SimpleRoots(g2);
[ [ 1, 0, 0 ], [ 0, 1, 0 ], [ 0, 0, 1 ] ]
gap> SimpleCoroots(g2);
[ [ 2, -1, -1 ], [ -1, 2, E(5)^2+E(5)^3 ], [ -1, E(5)^2+E(5)^3, 2 ] ]
gap> Size(g2);
infinity
gap> mat := [[1,-1,0],[0,1,-1]];
[ [ 1, -1, 0 ], [ 0, 1, -1 ] ]
gap> mat := [[1,-1,0],[0,1,-1]];;
gap> IsCartanMatrix(mat*TransposedMat(mat));
true
gap> g3 := CoxeterGroupAsStandardReflectionGroup(mat, mat);
<Coxeter group of type A2>
gap> Print(g3, "\n");
CoxeterGroupAsStandardReflectionGroup( [ [ 1, -1, 0 ], [ 0, 1, -1 ] ], 
[ [ 1, -1, 0 ], [ 0, 1, -1 ] ] )
gap> Size(g3);
6
gap> g5 := CoxeterGroupAsFpGroup([[1,5,3],[5,1,2],[3,2,1]]);
<Coxeter group with 3 generators>
gap> Size(g5);
120
gap> CanSimpleRoots(g5);
false

#  degenerate types get the recognized type, "C", 2 is kept
gap> List([["D",2],["D",3],["I",2,4],["I",2,6],["C",2],["B",1]], 
>         a-> ReflectionName(CallFuncList(CoxeterGroup, a)));
[ "A1xA1", "A3", "B2", "G2", "C2", "A1" ]
gap> Size(Irr(CharacterTable(ComplexReflectionGroup(2, 2, 2))));
4

#  "sc"
gap> W := CoxeterGroup("E", 6, "sc");;
gap> GeneratingCoroots(W) = IdentityMat(6);
true
gap> GeneratingRoots(W) = TransposedMat(CartanMatrix("E", 6));
true

#  simple roots as in Bourbaki's tables
gap> checkbourbaki := function(arg...)
>   local W, V, t;
>   W := CallFuncList(CoxeterGroup, Concatenation(arg, ["bourbaki"]));
>   V := CallFuncList(CoxeterGroup, arg);
>   t := ReflectionType(W);
>   return Size(W) = Size(V) and ReflectionName(W) = ReflectionName(V) and
>     CartanMatrix(t) = CartanMatrix(W) and
>     ForAll([1..Length(t)], i-> CartanMatrix(W){t[i].indices}{t[i].indices}
>         = CartanMatrix(ReflectionType(V)[i]));
> end;;
gap> List([["A",4],["B",4],["C",4],["B",2],["C",2],["D",5],["E",6],["E",7],
>          ["F",4],["G",2],["A",2,"C",3,"G",2]], 
>         a-> CallFuncList(checkbourbaki, a));
[ true, true, true, true, true, true, true, true, true, true, true ]
gap> W := CoxeterGroup("E", 8, "bourbaki");;
gap> Set(Roots(W), r-> r*r); Set(Flat(Roots(W)));
[ 2 ]
[ -1, -1/2, 0, 1/2, 1 ]
gap> List(ReflectionType(CoxeterGroup("D", 5, "bourbaki")), t-> t.indices);
[ [ 4, 5, 3, 2, 1 ] ]
gap> W := CoxeterGroup("G", 2, "bourbaki");; GeneratingRoots(W);
[ [ 1, -1, 0 ], [ -2, 1, 1 ] ]
gap> GeneratingCoroots(W);
[ [ 1, -1, 0 ], [ -2/3, 1/3, 1/3 ] ]
gap> ReflectionType(W)[1].indices;
[ 2, 1 ]
gap> CoxeterGroup("H", 3, "bourbaki");
Error, CoxeterGroup: "bourbaki" only for types A, B, C, D, E, F, G
