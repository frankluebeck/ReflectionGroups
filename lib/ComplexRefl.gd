############################################################################
##  
#W  ComplexRefl.gd        GAP package ReflectionGroups          Frank Lübeck
##  
##  The files ComplexRefl.g{d,i} contain the construction of the 
##  irreducible finite complex reflection groups.
##  

DeclareGlobalFunction("ComplexReflectionGroup");
DeclareAttribute("ReflectionCoDegrees", CanGeneratingReflections);
DeclareAttribute("BraidRelations", CanGeneratingReflections);
