############################################################################
##  
#W  Utils.gd                                                    Frank Lübeck
##  
##  The  files   Utils.g{d,i}  contain   some  utility  functions   for  the
##  ReflectionGroups package.
## 

##  Functions for orbits
DeclareGlobalFunction("FullOrbits");
DeclareGlobalFunction("OrbitsAndWordsPerms");

##  Functions of semiechelon bases
DeclareGlobalFunction("SEBasis");
DeclareGlobalFunction("AddToSEBasis");
DeclareGlobalFunction("SpinVectors");
DeclareGlobalFunction("LinearlyIndependentRows");
DeclareGlobalFunction("RightInverseMatrix");
DeclareGlobalFunction("CHEVIE_EmptyFinitelyGeneratedGroup");

##  General operation to represent objects as a record
DeclareOperation("AsRecord", [IsObject]);

##  An attribute with high rank that must be set explicitly, 
##  we define a  method for PrintString if it is set.
DeclareAttribute("PrintNameAndArgs", IsObject, SUM_FLAGS-10);

##  We often want to look at list of small integers
DeclareGlobalFunction("IntListToString");
DeclareGlobalFunction("IntListTupleToString");

##  for TeX output
DeclareGlobalFunction("TeXBracket");
