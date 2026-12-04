############################################################################
##  
#W  PhiFactors.g          GAP package ReflectionGroups          Frank Lübeck
##  
##  The eigenvalues of the twisting element phi of an irreducible twisted
##  reflection coset on the basic invariants of the group, in the ordering
##  of the reflection degrees. (Translated from the CHEVIE data files for 
##  GAP 3.)
##  

CHEVIE.AddData("PhiFactors", "2A", n-> List([2..n+1], x-> (-1)^x));

CHEVIE.AddData("PhiFactors", "2D", n-> Concatenation(0*[1..n-1] + 1, [-1]));

CHEVIE.AddData("PhiFactors", "2I", m-> [1, -1]);

CHEVIE.AddData("PhiFactors", "3D", 4,
[ 1, E(3), 1, E(3)^2 ]);

CHEVIE.AddData("PhiFactors", "2E", 6,
[ 1, -1, 1, 1, -1, 1 ]);

CHEVIE.AddData("PhiFactors", "2F", 4,
[ 1, -1, 1, -1 ]);
