############################################################################
##  
#W  Hecke.gd              GAP package ReflectionGroups          Frank Lübeck
##  
##  The files Hecke.g{d,i} contain the character tables of Iwahori-Hecke
##  algebras of finite Coxeter groups and the class polynomials of basis
##  elements T_w.
##  

DeclareGlobalFunction("HeckeCharacterTable");
DeclareAttribute("HeckeCharacterTableParameters", IsNearlyCharacterTable);
DeclareAttribute("HeckeCharacterTableRootParameters", IsNearlyCharacterTable);
# cache of Hecke character tables of a Coxeter group
DeclareAttribute("CHEVIE_HeckeCharacterTables", CanCoxeterGenerators, 
                 "mutable");
DeclareGlobalFunction("HeckeClassPolynomials");
DeclareGlobalFunction("HeckeCharacterValues");
DeclareGlobalFunction("HeckeParameters");
DeclareGlobalFunction("GetSquareRoot");
