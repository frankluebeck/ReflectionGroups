############################################################################
##  
#W  Classes.gd            GAP package ReflectionGroups          Frank Lübeck
##  
##  The files Classes.g{d,i} contain the conjugacy classes, irreducible 
##  characters and related information for finite reflection groups with 
##  known reflection type, using the data collections.
##  

##  classes
DeclareAttribute("WordsClassRepresentatives", CanGeneratingReflections);
DeclareAttribute("ClassNames", CanGeneratingReflections);
DeclareAttribute("CHEVIE_TeXClassNames", CanGeneratingReflections);
DeclareAttribute("ClassParameters", CanGeneratingReflections);
DeclareOperation("ElementWordGeneratingReflections", 
                 [CanGeneratingReflections, IsList]);

##  characters
DeclareAttribute("CharacterParameters", CanGeneratingReflections);
DeclareAttribute("CharacterNames", CanGeneratingReflections);
DeclareAttribute("CHEVIE_TeXCharacterNames", CanGeneratingReflections);
DeclareAttribute("LowestPowerFakeDegrees", CanGeneratingReflections);
DeclareAttribute("HighestPowerFakeDegrees", CanGeneratingReflections);
DeclareAttribute("LowestPowerGenericDegrees", CanGeneratingReflections);
DeclareAttribute("HighestPowerGenericDegrees", CanGeneratingReflections);
DeclareAttribute("PositionId", CanGeneratingReflections);
# conjugacy classes and character table in the ordering of the data, 
# and the positions of the classes of W in the data classes
DeclareAttribute("CHEVIE_DataConjugacyClasses", CanGeneratingReflections);
DeclareAttribute("CHEVIE_DataCharacterTable", CanGeneratingReflections);
DeclareAttribute("CHEVIE_ClassPositionsData", CanGeneratingReflections);
# name of a conjugacy class from the data (used for viewing)
DeclareAttribute("CHEVIE_ClassName", IsCollection);
DeclareAttribute("PositionDet", CanGeneratingReflections);
DeclareAttribute("PositionsExteriorPowersReflection", 
                 CanGeneratingReflections);
