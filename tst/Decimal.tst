gap> a1 := DecimalApproximation(3/8);
0.375
gap> a2 := DecimalApproximation(E(3), 60);
-0.5+I*0.8660254037844386467637231707529361834714026269051903140279
gap> a3 := RealPart(a2);
-0.5
gap> a4 := ImaginaryPart(a2);
0.8660254037844386467637231707529361834714026269051903140279
gap> Mantissa(a4);
866025403784438646763723170752936183471402626905190314027903
gap> Precision(a4);
60
gap> Epsilon(a4);
1
gap> a5 := a4 - a1;
0.491025403784439
gap> a6 := DecimalApproximation(1/2);
0.5
gap> a7 := RealPart(DecimalApproximation(Sqrt(3)));
1.732050807568877
gap> TrulyLessDecimal(a6,a7);
true
gap> a:=RealPart(DecimalApproximation(Sqrt(3)));
1.732050807568877
gap> for i in [1..20] do a := a*a/a; od;
gap> TrulyLessDecimal(a6,a);
true
gap> HasPositiveRealPartCyc(Sqrt(3)-1/2);
true
gap> SqrtDecimalApproximation(3,60);
1.73205080756887729352744634150587236694280525381038062805581
gap> PiDecimalApproximation(60);
3.14159265358979323846264338327950288419716939937510582097494
gap> a:=E(5)+E(5)^-1;;
gap> b:=E(7)+E(7)^-1;;
gap> c:=E(11)+E(11)^-1;;
gap> d:=E(12)+E(12)^-1;;
gap> z:=[ -12230241886849032, -27721673763224765, 19808983844326917,
>       5079707604555803 ] * [a, b, c, d];;
gap> zd := DecimalApproximation(z,16);
0
gap> Precision(zd);
16
gap> Epsilon(zd);
1
gap> HasPositiveRealPartCyc(z);
false
gap> DecimalApproximation(z, 60);
-0.00000000000000000000000000000000003370445196523186594831975
