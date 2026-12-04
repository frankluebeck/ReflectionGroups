############################################################################
##  
#W  NatRep.gd             GAP package ReflectionGroups          Frank Lübeck
##  
##  The files NatRep.g{d,i} contain methods for the symmetric groups and the
##  Weyl groups of type B and D in their natural permutation 
##  representations.
##  

# filter for all reflection subgroups of natural symmetric groups
DeclareFilter("IsNaturalSymmetricReflectionGroup");
InstallTrueMethod(IsNaturalSymmetricReflectionGroup, IsNaturalSymmetricGroup);
InstallTrueMethod(CanIsLeftDescending, IsNaturalSymmetricReflectionGroup);

DeclareFilter("IsNaturalWeylBReflectionGroup");
InstallTrueMethod(CanIsLeftDescending, IsNaturalWeylBReflectionGroup);
DeclareFilter("IsNaturalWeylDReflectionGroup");
InstallTrueMethod(CanIsLeftDescending, IsNaturalWeylDReflectionGroup);

DeclareAttribute("CHEVIE_OrbitsMovedPoints", IsNaturalSymmetricReflectionGroup);

DeclareGlobalFunction("NaturalWeylB");
DeclareGlobalFunction("NaturalWeylD");
