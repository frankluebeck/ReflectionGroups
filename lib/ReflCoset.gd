############################################################################
##  
#W  ReflCoset.gd          GAP package ReflectionGroups          Frank Lübeck
##  
##  The files ReflCoset.g{d,i} contain functions for reflection cosets, in
##  particular for Coxeter cosets.
##  

DeclareFilter("IsReflectionCoset");
DeclareGlobalFunction("ReflectionCoset");
DeclareAttribute("ReducedRepresentative", IsReflectionCoset);
DeclareAttribute("CosetRepresentativeMatrix", IsReflectionCoset);
DeclareOperation("ReducedInRightCoset", [CanIsLeftDescending, IsPerm]);

##  attributes which are also defined for reflection groups
DeclareAttribute("ReflectionType", IsReflectionCoset);
DeclareAttribute("ReflectionDegrees", IsReflectionCoset);
DeclareAttribute("PhiFactors", IsReflectionCoset);
DeclareAttribute("WordsClassRepresentatives", IsReflectionCoset);
DeclareAttribute("ClassNames", IsReflectionCoset);
DeclareAttribute("CHEVIE_TeXClassNames", IsReflectionCoset);
DeclareAttribute("ClassParameters", IsReflectionCoset);
DeclareAttribute("ConjugacyClasses", IsReflectionCoset);
DeclareAttribute("CharacterParameters", IsReflectionCoset);
DeclareAttribute("CharacterNames", IsReflectionCoset);
DeclareAttribute("CHEVIE_TeXCharacterNames", IsReflectionCoset);
