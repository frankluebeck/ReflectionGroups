gap> genrts := [[1,-1,0],[0,2,-1]];; gencrts := [[1,-1,0 ],[0,1,0]];;
gap> W := PermRootGroup(genrts, gencrts);
<reflection group with 2 generating reflections>
gap> rts := [[1,-1,0],[0,1,-1]];; # roots and coroots of GL3(K)
gap> W := ReflectionGroupByRoots(rts, rts);
<reflection group with 2 generating reflections>
gap> CartanMatrix(W);                                              
[ [ 2, -1 ], [ -1, 2 ] ]
gap> SemisimpleRank(W);
2
gap> LieRank(W);
3
gap> g2 := ReflectionGroupByRoots([ [ 1, -1, 0 ], [ -2, 1, 1 ] ]);
<reflection group with 2 generating reflections>
gap> Size(g2);
12
gap> LieRank(g2);
3
gap> SemisimpleRank(g2);
2
gap> cr := Coroots(g2);
[ [ 1, -1, 0 ], [ -2/3, 1/3, 1/3 ], [ -1, 1, 0 ], [ -1, 0, 1 ], 
  [ 1/3, -2/3, 1/3 ], [ 2/3, -1/3, -1/3 ], [ 1, 0, -1 ], [ 0, -1, 1 ], 
  [ -1/3, -1/3, 2/3 ], [ -1/3, 2/3, -1/3 ], [ 0, 1, -1 ], [ 1/3, 1/3, -2/3 ] ]
gap> r := Roots(g2);
[ [ 1, -1, 0 ], [ -2, 1, 1 ], [ -1, 1, 0 ], [ -1, 0, 1 ], [ 1, -2, 1 ], 
  [ 2, -1, -1 ], [ 1, 0, -1 ], [ 0, -1, 1 ], [ -1, -1, 2 ], [ -1, 2, -1 ], 
  [ 0, 1, -1 ], [ 1, 1, -2 ] ]
gap> GeneratingCoroots(g2);
[ [ 1, -1, 0 ], [ -2/3, 1/3, 1/3 ] ]
gap> List([1..Length(r)], i-> ReflectionMatrix(r[i],cr[i])) = Reflections(g2);
true
gap> g := ReflectionGroupByRoots([]);
<reflection group with 0 generating reflections>
gap> Roots(g);
[  ]
gap> Coroots(g);
[  ]
gap> GeneratingReflections(g);
[  ]
gap> LieRank(g);
1
gap> SemisimpleRank(g);
0
gap> Elements(g);
[ [ [ 1 ] ] ]
gap> CHEVIE_OrbitsAndWordsPermsCGR(g);
[  ]

#  roots in the basis of the generating roots
gap> g2 := ReflectionGroupByRoots([ [ 1, -1, 0 ], [ -2, 1, 1 ] ]);;
gap> RootsBySimples(g2);
[ [ 1, 0 ], [ 0, 1 ], [ -1, 0 ], [ 1, 1 ], [ 3, 1 ], [ 0, -1 ], [ -1, -1 ], 
  [ 2, 1 ], [ 3, 2 ], [ -3, -1 ], [ -2, -1 ], [ -3, -2 ] ]
gap> RootsBySimples(g2) * GeneratingRoots(g2) = Roots(g2);
true
gap> bad := ReflectionGroupByRoots([[1,0],[0,1],[1,1]]);;
gap> IsBasisGeneratingRoots(bad); RootsBySimples(bad);
false
fail

#  a non-parabolic reflection subgroup (long roots of G2)
gap> u := ReflectionSubgroup(g2, [2, 5]);;
gap> GeneratingRoots(u); Size(u);
[ [ -2, 1, 1 ], [ 1, -2, 1 ] ]
6
gap> RootsInclusion(u);
[ 2, 5, 6, 9, 10, 12 ]
gap> RootsBySimples(u);
[ [ 1, 0 ], [ 0, 1 ], [ -1, 0 ], [ 1, 1 ], [ 0, -1 ], [ -1, -1 ] ]
gap> CartanMatrix(u);
[ [ 2, -1 ], [ -1, 2 ] ]
gap> Coroots(u) = Coroots(g2){RootsInclusion(u)};
true

#  coroots are consistent with explicitly set roots
gap> cr := Coroots(g2);;
gap> g2b := ReflectionGroupByRoots([ [ 1, -1, 0 ], [ -2, 1, 1 ] ]);;
gap> p := Concatenation([1,2], [12,11..3]);;
gap> SetRoots(g2b, Roots(g2){p});
gap> Coroots(g2b) = cr{p};
true

#  a complex reflection, the roots contain multiples
gap> c3 := ReflectionGroupByRoots([[1]], [3]);;
gap> Roots(c3); Size(c3);
[ [ 1 ], [ E(3) ], [ E(3)^2 ] ]
3
gap> EigenvaluesGeneratingReflections(c3);
[ E(3) ]
gap> CartanMatrix(c3);
[ [ -2*E(3)-E(3)^2 ] ]

#  group permuting roots
gap> w := PermRootGroup([[1,-1,0],[0,1,-1]]);;
gap> Print(w, "\n");
PermRootGroup( [ [ 1, -1, 0 ], [ 0, 1, -1 ] ] )
gap> Size(w); PermsRoots(w);
6
[ (1,3)(2,4)(5,6), (1,4)(2,5)(3,6) ]
gap> Coroots(w) = Roots(w);
true
gap> u := ReflectionSubgroup(w, [3]);; GeneratingRoots(u); RootsInclusion(u);
[ [ -1, 1, 0 ] ]
[ 3, 1 ]
gap> BaseExtensionRoots(w);
[ [ [ 1, 1, 1 ] ], [ [ 1 ], [ 0 ], [ 0 ] ] ]
