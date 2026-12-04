############################################################################
##  
#W  CoxGen.gd            GAP package ReflectionGroups          Frank Lübeck
##  
##  The files lib/CoxGen.g{d,i} contain basic functions  for Cartan
##  matrices, Coxeter matrices and general Coxeter groups.
##  

# testing matrices
DeclareGlobalFunction("IsCoxeterMatrix");
DeclareGlobalFunction("IsCartanMatrix");

# conversions
DeclareGlobalFunction("CoxeterMatrixCartanMatrix");
DeclareGlobalFunction("CartanMatrixCoxeterMatrix");

# basic filter that indicates that Coxeter generators of a group can
# be computed, in particular such a group is a Coxeter group
DeclareCategory("CanCoxeterGenerators", CanGeneratingReflections);
# similarly for roots
DeclareCategory("CanSimpleRoots", CanGeneratingRoots);

# attributes
DeclareAttribute("CoxeterGenerators", CanCoxeterGenerators);
DeclareAttribute("CoxeterMatrix", CanCoxeterGenerators);
DeclareAttribute("SimpleRoots", CanSimpleRoots);
DeclareAttribute("SimpleCoroots", CanSimpleRoots);

# general implication `HasCoxeterGenerators' -> `CanCoxeterGenerators'
InstallTrueMethod(CanCoxeterGenerators, HasCoxeterGenerators);

# special case of generating reflections
InstallMethod(GeneratingReflections, ["CanCoxeterGenerators"], 
              CoxeterGenerators);

# general implication `HasSimpleRoots' -> `CanSimpleRoots'
InstallTrueMethod(CanSimpleRoots, HasSimpleRoots);
InstallTrueMethod(IsBasisGeneratingRoots, CanSimpleRoots);
InstallMethod(GeneratingRoots, ["CanSimpleRoots"], SimpleRoots);
InstallMethod(GeneratingCoroots, ["CanSimpleRoots"], SimpleCoroots);
# simple roots define a Coxeter group, the corresponding reflections are
# Coxeter generators
InstallTrueMethod(CanCoxeterGenerators, CanSimpleRoots);
InstallMethod(CoxeterGenerators, ["CanSimpleRoots"], 
              MatricesGeneratingReflections);


# creating Coxeter groups
DeclareCategory("IsStandardReflectionGroup", 
                CanCoxeterGenerators and CanSimpleRoots);
DeclareOperation("CoxeterGroupAsStandardReflectionGroup", [IsObject, IsObject]);
DeclareOperation("CoxeterGroupAsStandardReflectionGroup", [IsObject]);
DeclareOperation("CoxeterGroupAsFpGroup", [IsObject]);

# special reflection subgroups
DeclareCategory("IsStandardParabolicSubgroup", 
                     CanCoxeterGenerators and HasReflectionParent);

# a multi-purpose function that uses functionality from various other files
DeclareGlobalFunction("CoxeterGroup");

