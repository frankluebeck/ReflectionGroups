############################################################################
##  
#W  lib/Decimal.gd GAP package ReflectionGroups Frank Lübeck 
##  
##  The  files   lib/Decimal.g{d,i}  provide   utilities  for   fixed  point
##  approximations of cyclotomic numbers in GAP.
##  
##  This is based on Jean Michel's  GAP3 deposit decimal.g. In addition this
##  implementation introduces  a simple  interval arithmetic such  that real
##  cyclotomic numbers can be compared strictly.
##  

## filters for real decimal numbers and complex numbers
DeclareCategory("IsDecimalApproximation", IsRingElementWithInverse);
DeclareCategory("IsComplexNumber", IsRingElementWithInverse);

## attributes for such elements
DeclareAttribute("Mantissa", IsDecimalApproximation);
DeclareAttribute("Precision", IsDecimalApproximation);
DeclareAttribute("Epsilon", IsDecimalApproximation);
DeclareAttribute("RealPart", IsComplexNumber);
DeclareAttribute("ImaginaryPart", IsComplexNumber);

## for mapping other objects into these new ones
DeclareOperation("DecimalApproximation", [IsRingElement, IsInt]);
DeclareOperation("ComplexNumber", [IsRingElement, IsRingElement]);

## types for such elements
BindGlobal("RealApprType", 
  NewType(NewFamily(""), IsDecimalApproximation and
                         IsAttributeStoringRep and
                         HasMantissa and HasPrecision and HasEpsilon));
BindGlobal("ComplexType", 
  NewType(NewFamily(""), IsComplexNumber and
                         IsAttributeStoringRep
                         and HasRealPart and HasImaginaryPart));

## the complex number I (in printed output of complex numbers it is shown
## as "I")
BindGlobal("ComplexI", 
           Objectify(ComplexType, rec(RealPart := 0, ImaginaryPart := 1)));

## names of some functions
DeclareGlobalFunction("NewtonRoU");
DeclareGlobalFunction("NewtonSqrt");
DeclareGlobalFunction("SqrtDecimalApproximation");
