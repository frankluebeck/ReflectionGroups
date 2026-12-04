#  tests for induction tables
gap> START_TEST("Induction.tst");

#  compare with CHEVIE in GAP 3
gap> ReadPackage("ReflectionGroups", "tst/gap3/induction.g");
true
gap> Filtered(GAP3INDUCTION, function(r)
>   local W, H;
>   W := CallFuncList(CoxeterGroup, r[1]); 
>   H := ReflectionSubgroup(W, r[2]);
>   return InductionMatrix(InductionTable(H, W)) <> r[3] or
>          InductionMatrix(jInductionTable(H, W)) <> r[4] or
>          InductionMatrix(JInductionTable(H, W)) <> r[5];
> end);
[  ]

#  Frobenius reciprocity: degrees and the induced trivial character
gap> W := CoxeterGroup("F", 4);;
gap> H := ReflectionSubgroup(W, [1, 2, 3]);;
gap> m := InductionMatrix(InductionTable(H, W));;
gap> deg := List(Irr(CharacterTable(W)), x-> x[1]);;
gap> degH := List(Irr(CharacterTable(H)), x-> x[1]);;
gap> deg * m = degH * Size(W) / Size(H);
true
gap> m * degH = deg;
true
gap> t := jInductionTable(H, W);
<j-induction table from B3 to F4>
gap> t := JInductionTable(H, W);
<J-induction table from B3 to F4>

#  the Browse method (if Browse is available), quit immediately
gap> if IsPackageMarkedForLoading("Browse", "") then
>   ValueGlobal("BrowseData").SetReplay("Q");
>   ValueGlobal("Browse")(t);
>   ValueGlobal("BrowseData").SetReplay(false);
> fi;

#  printing
gap> Print(t, "\n");
JInductionTable(ReflectionSubgroup( CoxeterGroup( "F", 4 ), 
[ 1, 2, 3 ] ), CoxeterGroup( "F", 4 ))
gap> K := ReflectionSubgroup(ReflectionSubgroup(W, [1, 2, 9, 16]), [1, 3]);;
gap> Print(K, "\n");
ReflectionSubgroup( CoxeterGroup( "F", 4 ), [ 1, 9 ] )
gap> STOP_TEST("Induction.tst", 0);
