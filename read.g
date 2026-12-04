############################################################################
##  
#W  read.g               GAP package ReflectionGroups           Frank Lübeck
##  
##  Reading implementations.

ReadPackage("ReflectionGroups", "lib/Utils.gi");
ReadPackage("ReflectionGroups", "lib/Decimal.gi");
ReadPackage("ReflectionGroups", "lib/DataTree.gi");
ReadPackage("ReflectionGroups", "lib/CHEVIE.gi");
ReadPackage("ReflectionGroups", "lib/Symbols.gi");
ReadPackage("ReflectionGroups", "lib/CycPol.gi");
ReadPackage("ReflectionGroups", "lib/GenRefl.gi");
ReadPackage("ReflectionGroups", "lib/GenRoot.gi");
ReadPackage("ReflectionGroups", "lib/CoxGen.gi");
ReadPackage("ReflectionGroups", "lib/PermRoot.gi");
ReadPackage("ReflectionGroups", "lib/LeftDesc.gi");
ReadPackage("ReflectionGroups", "lib/CoxWord.gi");
ReadPackage("ReflectionGroups", "lib/ReflType.gi");
ReadPackage("ReflectionGroups", "lib/ComplexRefl.gi");
ReadPackage("ReflectionGroups", "lib/Classes.gi");
ReadPackage("ReflectionGroups", "lib/ReflCoset.gi");
ReadPackage("ReflectionGroups", "lib/Hecke.gi");
ReadPackage("ReflectionGroups", "lib/Induction.gi");
ReadPackage("ReflectionGroups", "lib/NatRep.gi");
if IsPackageMarkedForLoading("Browse", "") then
  ReadPackage("ReflectionGroups", "lib/InductionBrowse.gi");
fi;

# placeholders for the data in the data/ directory
ReadPackage("ReflectionGroups", "data/index.g");
