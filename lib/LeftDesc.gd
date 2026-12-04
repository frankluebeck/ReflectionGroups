############################################################################
##  
#W  LeftDesc.gd          GAP package ReflectionGroups          Frank Lübeck
##  
##  The files lib/LeftDesc.g{d,i} contain basic functions  for Coxeter 
##  groups which allow to decide if multiplication by a  generator makes 
##  an element shorter.
##  

# basic filter
DeclareCategory("CanIsLeftDescending", CanCoxeterGenerators);

# corresponding operation
DeclareOperation("IsLeftDescending", 
                 [CanCoxeterGenerators, IsMultiplicativeElement, IsInt]);

# for roots
DeclareOperation("IsPositiveRoot", [CanSimpleRoots, IsVector]);
DeclareAttribute("CHEVIE_SimpleRootsRightInverse", CanSimpleRoots);

# utilities
DeclareOperation("FirstLeftDescending", 
                  [CanIsLeftDescending, IsMultiplicativeElement]);
DeclareOperation("LeftDescentSet", 
                  [CanIsLeftDescending, IsMultiplicativeElement]);
DeclareOperation("RightDescentSet", 
                  [CanIsLeftDescending, IsMultiplicativeElement]);
DeclareOperation("ReducedRightCosetRepresentative",
                  [CanIsLeftDescending, IsMultiplicativeElement]);
DeclareOperation("ReducedDoubleCosetRepresentative",
   [CanIsLeftDescending, IsMultiplicativeElement, CanIsLeftDescending]);

DeclareOperation("CoxeterLength", 
                  [CanIsLeftDescending, IsMultiplicativeElement]);

# finite Coxeter groups permuting roots have a fast method
InstallTrueMethod(CanIsLeftDescending, IsPermutingRoots and CanSimpleRoots);
