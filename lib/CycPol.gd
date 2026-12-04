############################################################################
##  
#W  CycPol.gd             GAP package ReflectionGroups          Frank Lübeck
##  
##  The files CycPol.g{d,i} contain functions for 'CycPol's: rational 
##  functions in one variable whose zeroes and poles are 0 or roots of 
##  unity, stored in factorized form (as in the CHEVIE package by Jean 
##  Michel for GAP 3).
##  

DeclareCategory("IsCycPol", IsMultiplicativeElementWithInverse);
DeclareGlobalFunction("CycPol");
DeclareGlobalFunction("AsRootOfUnity");
DeclareGlobalFunction("PhiDecompositions");
DeclareGlobalVariable("CYCPOL_SPECIAL_FACTORS");
DeclareOperation("EnnolaTwist", [IsCycPol, IsCyc]);
DeclareOperation("DescentOfScalars", [IsCycPol, IsInt]);
DeclareGlobalFunction("LcmCycPol");
DeclareGlobalFunction("StringCycPol");
