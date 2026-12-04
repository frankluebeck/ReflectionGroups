############################################################################
##  
#W  init.g               GAP package ReflectionGroups           Frank Lübeck
##  
##  Reading declarations.

# a global record for various data and helper functions (it may be 
# created by another package already)
if not IsBound(CHEVIE) then
  BindGlobal("CHEVIE", rec());
fi;

ReadPackage("ReflectionGroups", "lib/Utils.gd");
ReadPackage("ReflectionGroups", "lib/Decimal.gd");
ReadPackage("ReflectionGroups", "lib/DataTree.gd");
ReadPackage("ReflectionGroups", "lib/Symbols.gd");
ReadPackage("ReflectionGroups", "lib/CycPol.gd");
ReadPackage("ReflectionGroups", "lib/GenRefl.gd");
ReadPackage("ReflectionGroups", "lib/GenRoot.gd");
ReadPackage("ReflectionGroups", "lib/CoxGen.gd");
ReadPackage("ReflectionGroups", "lib/PermRoot.gd");
ReadPackage("ReflectionGroups", "lib/LeftDesc.gd");
ReadPackage("ReflectionGroups", "lib/CoxWord.gd");
ReadPackage("ReflectionGroups", "lib/ReflType.gd");
ReadPackage("ReflectionGroups", "lib/ComplexRefl.gd");
ReadPackage("ReflectionGroups", "lib/Classes.gd");
ReadPackage("ReflectionGroups", "lib/ReflCoset.gd");
ReadPackage("ReflectionGroups", "lib/Hecke.gd");
ReadPackage("ReflectionGroups", "lib/Induction.gd");
ReadPackage("ReflectionGroups", "lib/NatRep.gd");
