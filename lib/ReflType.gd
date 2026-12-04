############################################################################
##  
#W  ReflType.gd           GAP package ReflectionGroups          Frank Lübeck
##  
##  The files ReflType.g{d,i} contain functions for the classification types
##  of (finite and affine) Coxeter groups and other reflection groups, and 
##  the access to data collections via these types.
##  

##  types from arguments like "A", 3, "B", 2
DeclareGlobalFunction("ReflectionTypeFromArgs");

##  the reflection type of groups and Cartan matrices
DeclareAttribute("ReflectionType", CanGeneratingReflections);
DeclareGlobalFunction("ReflectionTypeCartanMatrix");
DeclareGlobalFunction("CHEVIE_TwoTree");

##  data lookup using a type
DeclareGlobalFunction("TypeKeys");
DeclareGlobalFunction("TypeData");

##  names and diagrams
DeclareOperation("ReflectionName", [IsObject]);
DeclareOperation("PrintDiagram", [IsObject]);

##  degrees
DeclareAttribute("ReflectionDegrees", CanGeneratingReflections);

##  lengths of roots (for subsystems of short roots)
DeclareAttribute("RootLengths", CanSimpleRoots);

##  positions of highest roots and coroots of the irreducible components
DeclareAttribute("PositionsHighestRoots", CanSimpleRoots);
DeclareAttribute("PositionsHighestCoroots", CanSimpleRoots);
DeclareSynonymAttr("PositionsHighestShortRoots", PositionsHighestCoroots);
