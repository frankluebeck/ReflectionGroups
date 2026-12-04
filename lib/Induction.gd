############################################################################
##  
#W  Induction.gd          GAP package ReflectionGroups          Frank Lübeck
##  
##  The files Induction.g{d,i} contain functions for tables of induced 
##  characters from reflection subgroups.
##  

DeclareCategory("IsInductionTable", IsObject);
BindGlobal("InductionTableFamily", NewFamily("InductionTableFamily"));
BindGlobal("InductionTableType", NewType(InductionTableFamily, 
                         IsInductionTable and IsAttributeStoringRep));

DeclareAttribute("InductionMatrix", IsInductionTable);
DeclareGlobalFunction("InductionTable");
DeclareGlobalFunction("jInductionTable");
DeclareGlobalFunction("JInductionTable");
