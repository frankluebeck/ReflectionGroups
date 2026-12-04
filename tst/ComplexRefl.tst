#  tests for complex reflection groups, compare with CHEVIE in GAP 3
gap> START_TEST("ComplexRefl.tst");
gap> ReadPackage("ReflectionGroups", "tst/gap3/complex.g");
true
gap> check := function(r)
>   local W, bad;
>   W := CallFuncList(ComplexReflectionGroup, r.args);
>   bad := [];
>   if GeneratingReflections(W) <> r.gens then Add(bad, "gens"); fi;
>   if Size(W) <> r.size then Add(bad, "size"); fi;
>   if ReflectionDegrees(W) <> r.degrees then Add(bad, "degrees"); fi;
>   if ReflectionCoDegrees(W) <> r.codegrees then Add(bad, "codegrees"); fi;
>   if Length(Roots(W)) <> r.nroots then Add(bad, "nroots"); fi;
>   if ReflectionName(W) <> r.name then Add(bad, "name"); fi;
>   return bad;
> end;;
gap> Filtered(GAP3CMPLXDATA, r-> check(r) <> []);;
gap> List(last, r-> [r.args, r.name, check(r)]);
[  ]
gap> ReflectionName(ComplexReflectionGroup(6, 6, 2));
"G2"

#  the order is the product of the degrees, number of reflections
gap> ForAll(GAP3CMPLXDATA, r-> r.size = Product(r.degrees));
true
gap> W := ComplexReflectionGroup(25);;
gap> Sum(ReflectionDegrees(W) - 1) = Number(Elements(W), w-> 
>     Rank(ReflectionRepresentationMatrix(W, w) - IdentityMat(3)) = 1);
true

#  Coxeter groups
gap> List([23, 28, 30, 35, 36, 37], n-> ReflectionName(ComplexReflectionGroup(n)));
[ "H3", "F4", "H4", "E6", "E7", "E8" ]
gap> List([[1,1,1],[1,1,4],[2,1,1],[2,1,3],[2,2,4],[5,5,2]], a->
>      ReflectionName(CallFuncList(ComplexReflectionGroup, a)));
[ "A0", "A3", "A1", "B3", "D4", "I2(5)" ]
gap> ComplexReflectionGroup(4, 3, 2);
Error, ComplexReflectionGroup: (p,q,r) must satisfy: p, q, r > 0, q | p, and r\
 = 1 implies q = 1

#  names, codegrees, braid relations
gap> W := ComplexReflectionGroup(4, 2, 3);
<reflection group of type G423>
gap> ReflectionName(W : TeX);
"G_{4,2,3}"
gap> ReflectionName(ComplexReflectionGroup(10, 5, 2));
"G(10,5,2)"
gap> ReflectionName(ComplexReflectionGroup(3, 1, 1));
"Z3"
gap> BraidRelations(W);
[ [ [ 1, 2, 3 ], [ 2, 3, 1 ] ], [ [ 1, 2, 3 ], [ 3, 1, 2 ] ], 
  [ [ 2, 4, 2 ], [ 4, 2, 4 ] ], [ [ 3, 4, 3 ], [ 4, 3, 4 ] ], 
  [ [ 1, 4 ], [ 4, 1 ] ] ]
gap> STOP_TEST("ComplexRefl.tst");
