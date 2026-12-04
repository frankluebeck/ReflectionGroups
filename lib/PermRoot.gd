############################################################################
##
#W  PermRoot.gd           GAP package ReflectionGroups          Frank Lübeck
##
##  The files PermRoot.g{d,i} contain functions for finite reflection
##  groups which are represented as permutation groups on their roots, in
##  particular for finite Coxeter groups with a root system.
##

##  groups whose elements are permutations of their roots (or of the roots
##  of their reflection parent)
DeclareFilter("IsPermutingRoots");
InstallTrueMethod(IsPermGroup and CanGeneratingRoots, IsPermutingRoots);

##  the positive roots of a Cartan matrix
DeclareGlobalFunction("RootsCartanMatrix");

##  test for finite Coxeter groups
DeclareGlobalFunction("IsFiniteCoxeterMatrix");

##  constructor for finite Coxeter groups
DeclareGlobalFunction("CoxeterGroupPermutingRoots");

##  attributes for finite Coxeter groups with root system
DeclareAttribute("NrPositiveRoots", CanSimpleRoots);
DeclareAttribute("CorootsBySimples", CanGeneratingRoots);
DeclareOperation("SimpleRootsSubsystem", [CanSimpleRoots, IsList]);

##  general finite reflection groups permuting roots
DeclareGlobalFunction("PermRootGroup");

##  matrices of elements in the reflection representation (MatXPerm and
##  PermMatX in CHEVIE)
DeclareOperation("ReflectionRepresentationMatrix", 
                 [CanGeneratingRoots, IsMultiplicativeElement]);
DeclareOperation("ElementReflectionRepresentationMatrix", 
                 [CanGeneratingRoots, IsMatrix]);
DeclareAttribute("BasisForReflectionRepresentation", CanGeneratingRoots);
