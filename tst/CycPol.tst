#  tests for CycPols
gap> START_TEST("CycPol.tst");

#  compare factorizations with CHEVIE in GAP 3
gap> ReadPackage("ReflectionGroups", "tst/gap3/cycpol.g");
true
gap> q := Indeterminate(Cyclotomics, "q");;
gap> ForAll(GAP3CYCPOL, function(r)
>   local p, c, cc;
>   p := LaurentPolynomialByCoefficients(CyclotomicsFamily, r[1], r[2], 
>          IndeterminateNumberOfLaurentPolynomial(q));
>   c := CycPol(p);
>   if IsPolynomial(c!.coeff) then 
>     cc := CoefficientsOfLaurentPolynomial(c!.coeff); 
>   else 
>     cc := c!.coeff; 
>   fi;
>   return [cc, c!.valuation, c!.vcyc] = r{[3..5]} and Value(c, q) = p;
> end);
true

#  arithmetic
gap> q := Indeterminate(Rationals, "q");;
gap> a := CycPol(q^6 - 1);; b := CycPol(q^4 - 1);;
gap> a * b; a / b; a^-2; 3*a;
P1^2P2^2P3P4P6
P3P4^-1P6
P1^-2P2^-2P3^-2P6^-2
3P1P2P3P6
gap> Value(a/b, 2); (2^6-1)/(2^4-1);
21/5
21/5
gap> a < b; a = CycPol([1, 0, 1, 2, 3, 6]);
false
true
gap> ComplexConjugate(CycPol([E(3), 0, 1/3]));
E(3)^2P''3
gap> CycPol(E(5)); One(a); Inverse(CycPol([2, 1, 1]));
E(5)
1
1/2q^-1P1^-1

#  the Poincare polynomial of E8
gap> W := CoxeterGroup("E", 8);;
gap> CycPol(Product(ReflectionDegrees(W), d-> (q^d-1)/(q-1)));
P2^8P3^4P4^4P5^2P6^4P7P8^2P9P10^2P12^2P14P15P18P20P24P30
gap> STOP_TEST("CycPol.tst");
