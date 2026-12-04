############################################################################
##
#W  CoxWord.gd            GAP package ReflectionGroups          Frank Lübeck
##
##  The files CoxWord.g{d,i} contain functions to create, reduce, multiply
##  and evaluate Coxeter words.
##

# Coxeter words are objects which know their Coxeter group
DeclareCategory("IsCoxeterWord", IsMultiplicativeElementWithInverse);
BindGlobal("CoxeterWordsFamily",
           NewFamily("CoxeterWordsFamily", IsCoxeterWord));
DeclareProperty("IsReducedCoxeterWord", IsCoxeterWord);

DeclareOperation("CoxeterWord", [CanCoxeterGenerators, IsObject]);
DeclareOperation("ElementCoxeterWord", [CanCoxeterGenerators, IsObject]);
DeclareOperation("ReducedCoxeterWord", [IsCoxeterWord]);

DeclareAttribute("LongestCoxeterElement", CanIsLeftDescending);
DeclareAttribute("LongestCoxeterWord", CanIsLeftDescending);
DeclareOperation("CoxeterElements", [CanIsLeftDescending, IsInt]);
DeclareOperation("CoxeterLength", [IsCoxeterWord]);
