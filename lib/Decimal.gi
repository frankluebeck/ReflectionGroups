############################################################################
##  
#W  lib/Decimal.gi GAP package ReflectionGroups Frank Lübeck 
##  
##  The  files   lib/Decimal.g{d,i}  provide   utilities  for   fixed  point
##  approximations of cyclotomic numbers in GAP.
##  
##  This is based on Jean Michel's  GAP3 deposit decimal.g. In addition this
##  implementation introduces  a simple  interval arithmetic such  that real
##  cyclotomic numbers can be compared strictly.
##  

# default precision, user can change it
GAPInfo.DefaultDecimalPrecision := 16;


###########################################################################
##  
##  <#GAPDoc Label="DecimalApproximation">
##  <ManSection>
##  <Filt Name="IsDecimalApproximation" Arg="a"  Type="category"/>
##  <Returns><K>true</K> or <K>false</K></Returns>
##  <Attr Name="Mantissa" Arg="a" />
##  <Attr Name="Precision" Arg="a" />
##  <Attr Name="Epsilon" Arg="a" />
##  <Returns>integers</Returns>
##  <Description>
##  <Ref Filt="IsDecimalApproximation"  /> returns <K>true</K>  for additive
##  and  multiplicative elements  <Arg>a</Arg>  which  have attributes  <Ref
##  Attr="Mantissa"  />, <Ref  Attr="Precision" />  and <Ref  Attr="Epsilon"
##  />.  Such  an  element  is  interpreted  as  a  real  number  which  has
##  distance  at most  <C>Epsilon(a) /  10&circum;Precision(a)</C> from  the
##  number <C>Mantissa(a) / 10&circum;Precision(a)</C>. Arithmetic with such
##  numbers is done via an interval arithmetic. <P/>
##  
##  If a  lot of  arithmetic is  done with  such decimal  approximations the
##  value  of  <Ref  Attr="Epsilon"  />  can become  big,  since  with  each
##  operation worst case estimates for the error are made. <P/>
##  
##  In arithmetic  expressions we allow  rational numbers as  operands, they
##  are implicitly  substituted by approximations  of the same  precision as
##  the other operand.
##  </Description>
##  </ManSection>
##  
##  <ManSection>
##  <Oper Arg="c[, prec]" Name="DecimalApproximation" />
##  <Returns>an object in <Ref Filt="IsDecimalApproximation" /> or in <Ref
##  Filt="IsComplexNumber"/> with real and imaginary part in <Ref
##  Filt="IsDecimalApproximation" /></Returns>
##  
##  <Description>
##  With  this  operation  real  approximations   can  be  created.  If  the
##  second  argument  <A>prec</A>   is  given  it  will   be  the  precision
##  of  the   result.  If  it  is   omitted,  then  the  current   value  of
##  <C>GAPInfo.DefaultDecimalPrecision</C> (which is  set to <C>16</C> while
##  loading  the package,  and can  be  changed by  the user)  will be  used
##  instead. <P/>
##  
##  There are methods for the following types of <A>c</A>:
##  <List >
##  <Mark>real   cyclotomic</Mark><Item>returns  a   decimal  approximation,
##  see  the  comment  below  for  what   this  means  if  <A>c</A>  is  not
##  rational.</Item>
##  <Mark>non-real    cyclotomic</Mark><Item>the   result    is   in    <Ref
##  Filt="IsComplexNumber"/> and  the real  and imaginary parts  are decimal
##  approximations.</Item>
##  <Mark>complex  number</Mark><Item>the result  is a  complex number  with
##  <Ref Oper="DecimalApproximation"  /> applied  to the real  and imaginary
##  parts.</Item>
##  <Mark>decimal approximation</Mark><Item>returns a decimal approximation,
##  maybe with another precision.</Item>
##  </List>
##  
##  Note  that in  <Package>GAP</Package>  each cyclotomic  number has  well
##  defined  interpretation  within  the  complex  numbers,  <C>E(n)</C>  is
##  considered  as  <M>e^{{2 \pi  i  /  n}}</M>.  So,  the results  of  <Ref
##  Oper="DecimalApproximation"  /> are  also  well  defined for  cyclotomic
##  numbers.<P/>
##  
##  Do  not  confuse  <Ref  Attr="Precision"/> with  small  values  of  <Ref
##  Attr="Epsilon"/>;  the precision  only determines  the number  of digits
##  used for  the computation. If  a real  cyclotomic number has  very small
##  absolute value, it may be necessary  to use a high precision before <Ref
##  Oper="DecimalApproximation"/> returns something useful.
##  
##  <Example>
##  gap> GAPInfo.DefaultDecimalPrecision;
##  16
##  gap> a := DecimalApproximation(1/3);
##  0.333333333333333
##  gap> Mantissa(a); Precision(a); Epsilon(a);
##  3333333333333333
##  16
##  1
##  gap> 3/4*a;
##  0.25
##  gap> # see also 'SqrtDecimalApproximation'
##  gap> DecimalApproximation(Sqrt(3), 50);
##  1.7320508075688772935274463415058723669428052538104
##  gap> b := DecimalApproximation(E(20));
##  0.951056516295154+I*0.309016994374947
##  gap> b^5;
##  I
##  gap> DecimalApproximation(last, 3);
##  I
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>

## DecimalApproximation for Rationals
InstallMethod(DecimalApproximation, ["IsRat", "IsPosInt"],
function(x, n)
  local   xx,  res;
  xx := x * 10^n;
  if IsInt(xx) then
    res := rec(Mantissa := xx,
               Precision := n,
               Epsilon := 0);
  else
    res := rec(Mantissa := BestQuoInt(NumeratorRat(xx), DenominatorRat(xx)),
               Precision := n,
               Epsilon := 1);
  fi;
  Objectify(RealApprType, res);
  return res;
end);    

## Generic fallback, if precision not given
InstallOtherMethod(DecimalApproximation, ["IsObject"],
function(a) 
  return DecimalApproximation(a, GAPInfo.DefaultDecimalPrecision);
end);

## Changing the precision
InstallMethod(DecimalApproximation, ["IsDecimalApproximation", "IsPosInt"],
function(x, n)
  local   px,  q,  eps,  res;
  px := x!.Precision;
  if n < px then
    q := 10^(px-n);
    eps := x!.Epsilon/q;
    # the rounding error
    if x!.Mantissa mod q <> 0 then
      eps := eps + 1/2;
    fi;
    if not IsInt(eps) then
      eps := Int(eps) + 1;
    fi;
    res := rec(Mantissa := BestQuoInt(x!.Mantissa, q), 
               Precision := n,
               Epsilon := eps);
  else
    q := 10^(n-px);
    res := rec(Mantissa := x!.Mantissa * q, 
               Precision := n,
               Epsilon := x!.Epsilon * q);
  fi;
  Objectify(RealApprType, res);
  return res;
end);
    

## Addition for real decimals
InstallMethod(\+, ["IsDecimalApproximation", "IsDecimalApproximation"],
function(l, r)
  local   pl,  pr,  res;
  pl := l!.Precision;
  pr := r!.Precision;
  if pl < pr then
    r := DecimalApproximation(r, pl);
  elif pr < pl then
    l := DecimalApproximation(l, pr);
  fi;
  res := rec(Mantissa := l!.Mantissa + r!.Mantissa,
             Precision := l!.Precision,
             Epsilon := l!.Epsilon + r!.Epsilon);
  Objectify(RealApprType, res);
  return res;
end);

InstallMethod(ZeroOp, ["IsDecimalApproximation"], 
function(l)
  local   res;
  res := rec(Mantissa := 0,
             Precision := l!.Precision,
             Epsilon := 0);
  Objectify(RealApprType, res);
  return res;
end);

InstallMethod(AdditiveInverseOp, ["IsDecimalApproximation"], 
function(l)
  local   res;
  res := rec(Mantissa := -l!.Mantissa,
             Precision := l!.Precision,
             Epsilon := l!.Epsilon);
  Objectify(RealApprType, res);
  return res;
end);

InstallMethod(\+, ["IsDecimalApproximation", "IsRat"],
function(l, r)
  return l + DecimalApproximation(r, l!.Precision);
end);

InstallMethod(\+, ["IsRat", "IsDecimalApproximation"],
function(l, r)
  return DecimalApproximation(l, r!.Precision) + r;
end);

## now the same for multiplication
InstallMethod(\*, ["IsDecimalApproximation", "IsDecimalApproximation"],
function(l,r)
  local   pl,  pr,  pp,  eps,  res;
  pl := l!.Precision;
  pr := r!.Precision;
  if pl < pr then
    r := DecimalApproximation(r, pl);
  elif pr < pl then
    l := DecimalApproximation(l, pr);
    pl := l!.Precision;
  fi;
  pp := 10^pl;
  eps := l!.Epsilon * AbsInt(r!.Mantissa) + 
         r!.Epsilon * AbsInt(l!.Mantissa) + 
         l!.Epsilon * r!.Epsilon;
  if eps <> infinity then
    eps := QuoInt(eps, pp) + 1;
  fi;
  res := rec(Mantissa := BestQuoInt(l!.Mantissa * r!.Mantissa, pp),
             Precision := pl,
             Epsilon := eps);
  Objectify(RealApprType, res);
  return res;
end);

InstallMethod(OneOp, ["IsDecimalApproximation"], 
function(l)
  local   res;
  res := rec(Mantissa := 10^l!.Precision,
             Precision := l!.Precision,
             Epsilon := 0);
  Objectify(RealApprType, res);
  return res;
end);

InstallMethod(InverseOp, ["IsDecimalApproximation"], 
function(l)
  local   m,  q,  eps,  qq,  res;
  m := AbsInt(l!.Mantissa);
  if m = 0 then 
    Error("Division by zero!\n");
  fi;
  q := BestQuoInt(10^(2 * l!.Precision), m);
  if m <= l!.Epsilon then
    eps := infinity;
  else
    qq := BestQuoInt(10^(2 * l!.Precision), m - l!.Epsilon);
    eps := qq - q + 1;
  fi;
  res := rec(Mantissa := SignInt(l!.Mantissa) * q,
             Precision := l!.Precision,
             Epsilon := eps);
  Objectify(RealApprType, res);
  return res;
end);

##  to make division more accurate we add this method
InstallMethod(\/, ["IsDecimalApproximation", "IsDecimalApproximation"], 
function(l, r)
  local   pl,  pr,  mr,  ml,  pp,  q,  eps,  qq,  res;
  pl := l!.Precision;
  pr := r!.Precision;
  if pl < pr then
    r := DecimalApproximation(r, pl);
  elif pr < pl then
    l := DecimalApproximation(l, pr);
    pl := l!.Precision;
  fi;
  mr := AbsInt(r!.Mantissa);
  ml := AbsInt(l!.Mantissa);
  if mr = 0 then 
    Error("Division by zero!\n");
  fi;
  pp := 10^pl;
  q := BestQuoInt(ml * pp, mr);
  if mr <= r!.Epsilon or ml <= l!.Epsilon then
    eps := infinity;
  else
    qq := BestQuoInt((ml + l!.Epsilon) * pp, mr - r!.Epsilon);
    eps := qq - q + 1;
  fi;
  res := rec(Mantissa := SignInt(r!.Mantissa) * SignInt(l!.Mantissa) * q,
             Precision := l!.Precision,
             Epsilon := eps);
  Objectify(RealApprType, res);
  return res;
end);

##  ## arithmetic with infinity (still needed somewhere?)
##  InstallMethod(\+, ["IsInfinity", "IsCyc"], 
##  function(l, r) 
##    return infinity;
##  end);
##  InstallMethod(\+, ["IsCyc", "IsInfinity"], 
##  function(l, r) 
##    return infinity;
##  end);
##  InstallMethod(\+, ["IsInfinity", "IsInfinity"], 
##  function(l, r) 
##    return infinity;
##  end);
##  InstallMethod(\*, ["IsInfinity", "IsCyc"], 
##  function(l, r) 
##    return infinity;
##  end);
##  InstallMethod(\*, ["IsCyc", "IsInfinity"], 
##  function(l, r) 
##    return infinity;
##  end);
##  InstallMethod(\*, ["IsInfinity", "IsInfinity"], 
##  function(l, r) 
##    return infinity;
##  end);

## multiplication with Rationals
InstallMethod(\*, ["IsDecimalApproximation", "IsRat"],
function(l, r)
  return l * DecimalApproximation(r, l!.Precision);
end);

InstallMethod(\*, ["IsRat", "IsDecimalApproximation"],
function(l, r)
  return DecimalApproximation(l, r!.Precision) * r;
end);

## String for real decimals
InstallMethod(String, ["IsDecimalApproximation"],
function(a)
  local   res,  as,  i;
  res := "";
  if a!.Mantissa < 0 then 
    Add(res,'-');
  fi;
  as := BestQuoInt(AbsInt(a!.Mantissa),10);
  Append(res,String(QuoInt(as,10^(a!.Precision-1))));
  as := String(as mod(10^(a!.Precision-1)));
  as := Concatenation(".",List([1..a!.Precision-1-Length(as)],x->'0'),as);
  i := First([Length(as),Length(as)-1..1],x->as[x]<>'0');
  as := as{[1..i]};
  if as="." then as := "";fi;
  Append(res,as);
  return String(res);
end);

## XXX  InstallMethod(PrintObj, ["IsDecimalApproximation"],
##  function(a)
##    Print(String(a));
##  end);


##########################################################################
##  Now the arithmetic for complex numbers a + b I


###########################################################################
##  
##  <#GAPDoc Label="ComplexNumber">
##  <ManSection>
##  <Filt Name="IsComplexNumber" Arg="c"  Type="category"/>
##  <Returns><K>true</K> or <K>false</K></Returns>
##  <Attr Name="RealPart" Arg="c" />
##  <Attr Name="ImaginaryPart" Arg="c" />
##  <Returns>ring elements</Returns>
##  <Description>
##  <Ref  Filt="IsComplexNumber" />  returns  <K>true</K>  for additive  and
##  multiplicative  elements <Arg>c</Arg>  which  have  the attributes  <Ref
##  Attr="RealPart" />  and <Ref Attr="ImaginaryPart"  /> and are  added and
##  multiplied  like complex  numbers.  <P/> The  real  and imaginary  parts
##  themselves can  be any ring  elements like real cyclotomic  numbers, but
##  also decimal approximations of numbers, polynomials or others.
##  </Description>
##  </ManSection>
##  
##  <ManSection>
##  <Oper Arg="re, im" Name="ComplexNumber" />
##  <Meth Arg="c" Name="ComplexNumber" Label="IsCyc"/>
##  <Var Name="ComplexI" />
##  <Returns>an object in <Ref Filt="IsComplexNumber" /></Returns>
##  <Description>
##  In   the  first   general  form   this  operation   returns  an   object
##  <Code>a</Code> such  that <Code>IsComplexNumber(a)</Code> is  true and
##  <A>re</A>  and  <A>im</A>  are  its <Ref  Attr="RealPart"  />  and  <Ref
##  Attr="ImaginaryPart" />, respectively.<P/>
##  
##  For cyclotomic  numbers (see <Ref BookName="reference"  Filt="IsCyc" />)
##  <A>c</A> the second mentioned method returns the complex number with the
##  real and imaginary parts as cyclotomic numbers.<P/>
##  
##  For other  <A>c</A> the one argument  form is equivalent to  a call with
##  arguments <A>c</A> and <C>0*</C><A>c</A>.<P/>
##  
##  The  global  variable <Ref Var="ComplexI"/>  is  bound  to the  complex  number
##  <C>ComplexNumber(0, 1)</C>. Note that in the output of complex numbers it
##  is shown as <C>I</C>.<P/>
##  
##  <Example>
##  gap> a := 1/2 * ComplexNumber(Sqrt(2), -Sqrt(2));
##  1/2*E(8)-1/2*E(8)^3-I*(1/2*E(8)+1/2*E(8)^3)
##  gap> a^2;
##  -I
##  gap> x := Indeterminate(Rationals, "x");;
##  gap> b := ComplexNumber(1+x,3-x^2);
##  x+1-I*(x^2+3)
##  gap> b^2;
##  -x^4+7*x^2+2*x-8-I*(2*x^3-2*x^2+6*x+6)
##  gap> c := ComplexNumber(E(7));
##  1/2*E(7)+1/2*E(7)^6+I*(1/2*E(28)^3-1/2*E(28)^11)
##  gap> c^7;
##  1
##  gap> ComplexI^2;
##  -1
##  gap> ComplexI * ComplexNumber(2, 3);
##  -3+I*2
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
InstallMethod(ComplexNumber, ["IsRingElement", "IsRingElement"],
function(re, im)
  local   res;
  res := rec(RealPart := re,
             ImaginaryPart := im);
  Objectify(ComplexType, res);
  return res;
end);
# fallback for one argument: default is to consider l as real part
InstallOtherMethod(ComplexNumber, ["IsObject"],  function(l)
  return ComplexNumber(l, 0*l);
end);
# for cyclotomics we have an exact representation
InstallOtherMethod(ComplexNumber, ["IsCyc"],
function(l)
  local   lb,  res;
  lb := GaloisCyc(l, -1);
  res := rec(RealPart := (l + lb) / 2,
             ImaginaryPart := (l - lb) / 2 * E(4)^3);
  Objectify(ComplexType, res);
  return res;
end);

# approximation is for real and imaginary part
InstallMethod(DecimalApproximation, ["IsComplexNumber", "IsPosInt"],
function(l, n)
  local   res;
  res := rec(RealPart := DecimalApproximation(l!.RealPart, n),
             ImaginaryPart := DecimalApproximation(l!.ImaginaryPart, n));
  Objectify(ComplexType, res);
  return res;
end);
  
##  additive structure
InstallMethod(\+, ["IsComplexNumber", "IsComplexNumber"],
function(l, r)
  local   res;
  res := rec(RealPart := l!.RealPart + r!.RealPart,
             ImaginaryPart := r!.ImaginaryPart + l!.ImaginaryPart);
  Objectify(ComplexType, res);
  return res;
end);

InstallMethod(ZeroOp, ["IsComplexNumber"],
function(l)
  local   res;
  res := rec(RealPart := ZeroOp(l!.RealPart),
             ImaginaryPart := ZeroOp(l!.ImaginaryPart));
  Objectify(ComplexType, res);
  return res;
end);
  
InstallMethod(AdditiveInverseOp, ["IsComplexNumber"],
function(l)
  local   res;
  res := rec(RealPart := AdditiveInverseOp(l!.RealPart),
             ImaginaryPart := AdditiveInverseOp(l!.ImaginaryPart));
  Objectify(ComplexType, res);
  return res;
end);
  
InstallMethod(\+, ["IsComplexNumber", "IsRingElement"],
function(l, r)
  return l + ComplexNumber(r);
end);
InstallMethod(\+, ["IsRingElement", "IsComplexNumber"],
function(l, r)
  return ComplexNumber(l) + r;
end);

##  multiplicative structure
InstallMethod(\*, ["IsComplexNumber", "IsComplexNumber"],
function(l, r)
  local   res;
  res := rec(RealPart := l!.RealPart * r!.RealPart - l!.ImaginaryPart
             * r!.ImaginaryPart,
             ImaginaryPart := l!.RealPart * r!.ImaginaryPart +
             l!.ImaginaryPart * r!.RealPart);
  Objectify(ComplexType, res);
  return res;
end);

InstallMethod(OneOp, ["IsComplexNumber"],
function(l)
  local   res;
  res := rec(RealPart := OneOp(l!.RealPart),
             ImaginaryPart := ZeroOp(l!.ImaginaryPart));
  Objectify(ComplexType, res);
  return res;
end);

InstallMethod(InverseOp, ["IsComplexNumber"],
function(l)
  local   n,  res;
  n := l!.RealPart^2 + l!.ImaginaryPart^2;
  res := rec(RealPart := l!.RealPart / n,
             ImaginaryPart := l!.ImaginaryPart / n);
  Objectify(ComplexType, res);
  return res;
end);

InstallMethod(\*, ["IsComplexNumber", "IsRingElement"],
function(l, r)
  return l * ComplexNumber(r);
end);
InstallMethod(\*, ["IsRingElement", "IsComplexNumber"],
function(l, r)
  return ComplexNumber(l) * r;
end);

InstallMethod(RealPart, ["IsDecimalApproximation"], IdFunc);
  
## printing of complex numbers: a+I*b
InstallMethod(String, ["IsComplexNumber"],
function(l)
  local   sr,  si,  sig;
  sr := String(l!.RealPart);
  si := String(l!.ImaginaryPart);
  if sr = "0" then
    if si = "0" then
      return si;
    elif si = "1" then
      return "I";
    elif si = "-1" then
      return "-I";
    else
      if si[1] = '-' then
        sig := "-";
        si := si{[2..Length(si)]};
      else
        sig := "";
      fi;
      if '+' in si or '-' in si then
        si := Concatenation("(", si, ")");
      fi;
      return Concatenation(sig, "I*", si);
    fi;
  else
    if si = "0" then
      return sr;
    elif si = "1" then
      return Concatenation(sr, "+I");
    elif si = "-1" then
      return Concatenation(sr, "-I");
    else
      if si[1] = '-' then
        sig := "-";
        si := si{[2..Length(si)]};
      else
        sig := "+";
      fi;
      if '+' in si or '-' in si then
        si := Concatenation("(", si, ")");
      fi;
      return Concatenation(sr, sig, "I*", si);
    fi;
  fi;
end);

## XXX InstallMethod(PrintObj, "IsComplexNumber", 
##  function(l)
##    Print(String(l));
##  end);

######################################################################
## first n + 1 summands of exponential series
InstallOtherMethod(Exp, [IsObject, IsInt], function(x, n)
  local res, y, i;
  res := OneOp(x);
  y := res;
  for i in [1..n] do
    y := (1/i) * y * x ;
    res := res + y;  
  od;
  return res;
end);
######################################################################
## Exp for nilpotent elements
InstallOtherMethod(Exp, [IsObject], function(x)
  local res, y, zero, i;
  res := OneOp(x);
  y := res;
  zero := ZeroOp(y);
  i := 1;
  while y <> zero do
    y := y * x / i;
    res := res + y;
    i := i + 1;
  od;
  return res;
end);


InstallGlobalFunction(NewtonRoU, function(x, n)
  return ((n-1) * x + 1 / x^(n-1)) / n; 
end);

InstallGlobalFunction(NewtonSqrt, function(x, a)
  return (x * x + a) / (x + x);
end);


###########################################################################
##  
##  <#GAPDoc Label="SqrtDecimalApproximation">
##  <ManSection >
##  <Func Arg="r, prec" Name="SqrtDecimalApproximation" />
##  <Returns>decimal approximation</Returns>
##  <Description>
##  For a positive rational number or a positive real approximation <A>r</A>
##  this  function computes  the square  root to  precision <A>prec</A>  via
##  Newton approximation. This can be  much faster than via a representation
##  of the square root as cyclotomic number.
##  
##  <Example>
##  gap> # use 
##  gap> SqrtDecimalApproximation(2, 50);
##  1.4142135623730950488016887242096980785696718753769
##  gap> # instead of
##  gap> DecimalApproximation(Sqrt(2), 50);
##  1.4142135623730950488016887242096980785696718753769
##  </Example>
##  
##  </Description>
##  </ManSection>
##  <#/GAPDoc>

##  sqrt by Newton approximation
InstallGlobalFunction(SqrtDecimalApproximation, function(a, n)
  local   x,  y,  diff;
  a := DecimalApproximation(a, n);
  if n > 10 then
    x := DecimalApproximation(SqrtDecimalApproximation(a, QuoInt(n, 2)), n);
  else
    x := a;
  fi;
  y := ZeroOp(x);
  if IsDecimalApproximation(a) then 
    diff := AbsInt(y!.Mantissa - x!.Mantissa);
    while diff > 9 do
      y := x;
      x := NewtonSqrt(y, a);
      diff := AbsInt(y!.Mantissa - x!.Mantissa);
    od;
    x!.Epsilon := diff + 1;
  elif IsComplexNumber(x) then
    diff := Maximum(AbsInt(y!.RealPart!.Mantissa - x!.RealPart!.Mantissa),
                    AbsInt(y!.ImaginaryPart!.Mantissa - 
                           x!.ImaginaryPart!.Mantissa));
    while diff > 9 do
      y := x;
      x := NewtonSqrt(y, a);
      diff := Maximum(AbsInt(y!.RealPart!.Mantissa - x!.RealPart!.Mantissa),
                      AbsInt(y!.ImaginaryPart!.Mantissa - 
                             x!.ImaginaryPart!.Mantissa));
    od;
    x!.RealPart!.Epsilon := diff + 1;
    x!.ImaginaryPart!.Epsilon := diff + 1;
  else
    Error("non valid argument: ", a, "\n");
  fi;
  return x;
end);


###########################################################################
##  
##  <#GAPDoc Label="PiDecimalApproximation">
##  <ManSection >
##  <Func Arg="prec" Name="PiDecimalApproximation" />
##  <Returns>decimal approximation of <M>\pi</M></Returns>
##  <Description>
##  This  function  computes  the  decimal approximation  of  <M>\pi</M>  to
##  precision  <A>prec</A>. It  uses  a recursion  formula with  exponential
##  convergence, see&nbsp;<Cite Key="Koe87" />.
##  
##  <Example>
##  gap> PiDecimalApproximation(50);
##  3.1415926535897932384626433832795028841971693993751
##  gap> Mantissa(PiDecimalApproximation(707)) mod 10^13;
##  5892354201996
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>

##  recursive approximation of pi with exponential convergence, see
##  Koecher, Klassische elementare Analysis, Birkhäuser, 1987
# cache computed approximations
# (for precisions which are multiples of 50, we compute with some guard 
# digits and round, such that the result does not depend on earlier calls)
GAPInfo.PiDecimal := [];
BindGlobal("PiDecimalApproximation", function(prec)
  local   n,  alpha,  beta,  pi,  lastpi,  diff,  sqrtalpha;
  n := 50 * QuoInt(prec + 59, 50);
  if IsBound(GAPInfo.PiDecimal[n]) then
    return DecimalApproximation(GAPInfo.PiDecimal[n], prec);
  fi;
  alpha := SqrtDecimalApproximation(2, n);
  beta := ZeroOp(alpha);
  pi := 2 + alpha;
  lastpi := beta;
  diff := AbsInt(pi!.Mantissa - lastpi!.Mantissa);
  while diff > 9 do
    lastpi := pi;
    sqrtalpha := SqrtDecimalApproximation(alpha, n);
    beta := sqrtalpha * (beta + 1) / (beta + alpha);
    alpha := (sqrtalpha + 1 / sqrtalpha) / 2;
    pi := pi * beta * (1 + alpha) / (1 + beta);
    diff := AbsInt(pi!.Mantissa - lastpi!.Mantissa);
  od;
  pi!.Epsilon := diff + 1;
  GAPInfo.PiDecimal[n] := pi;
  return DecimalApproximation(pi, prec);
end);  

###########################################################################
##
##  <#GAPDoc Label="RealPartCycDecimalApproximation">
##  <ManSection >
##  <Func Arg="c, prec" Name="RealPartCycDecimalApproximation" />
##  <Returns>a decimal approximation</Returns>
##  <Description>
##  For a cyclotomic number <A>c</A> and a positive integer <A>prec</A> 
##  this function returns a decimal approximation of the real part of
##  <A>c</A> with precision <A>prec</A>. If the real part is zero, the 
##  result is exactly zero. This is used by the <Ref 
##  Oper="DecimalApproximation"/> method for cyclotomic numbers. The 
##  approximations of the needed real parts of roots of unity are cached,
##  and the result does not depend on earlier computations.
##  <Example>
##  gap> RealPartCycDecimalApproximation(E(5), 20);
##  0.3090169943749474241
##  gap> RealPartCycDecimalApproximation(E(4), 20);
##  0
##  gap> RealPartCycDecimalApproximation(E(5)+E(5)^4, 20);
##  0.6180339887498948482
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
## we cache real approximations of E(i)^r
GAPInfo.ROUREALDECIMAL := [];
BindGlobal("RealPartCycDecimalApproximation", function(l, n)
  local   r,  m,  pi,  res,  i, I, cache;
  # this makes sure that we detect 0 exactly
  l := ExtRepOfObj((l + GaloisCyc(l, -1)) / 2);
  r := Length(l);
  # We compute with some guard digits and round at the end. The cached 
  # values are stored for precisions which are multiples of 50, such that
  # the result does not depend on earlier computations.
  m := 50 * QuoInt(n + 59, 50);
  if not IsBound(GAPInfo.ROUREALDECIMAL[r]) then
    GAPInfo.ROUREALDECIMAL[r] := [];
  fi;
  cache := GAPInfo.ROUREALDECIMAL[r];
  if not IsBound(cache[m]) then
    pi := PiDecimalApproximation(m);
    cache[m] := [DecimalApproximation(1, m)]; 
    I := ComplexNumber(0, cache[m][1]);
    cache[m][r+1] := Exp(2*pi*I / r, m+5);
  fi;
  cache := cache[m];
  res := DecimalApproximation(0, m);
  for i in [1..r] do
    if l[i] <> 0 then
      if not IsBound(cache[i]) then
        cache[i] := RealPart(cache[r+1]^(i - 1));
      fi;
      res := res + l[i] * DecimalApproximation(cache[i], m);
    fi;
  od;
  return DecimalApproximation(res, n);
end);

InstallMethod(DecimalApproximation, ["IsCyc", "IsPosInt"],
function(l, n)
  local   res;
  # real case
  if GaloisCyc(l, -1) = l then
    return RealPartCycDecimalApproximation(l, n);
  fi;
  res := rec( RealPart := RealPartCycDecimalApproximation(l, n),
              ImaginaryPart :=
              RealPartCycDecimalApproximation(-E(4)*l, n));
  Objectify(ComplexType, res);
  return res;
end);

##  for convenience to apply DecimalApproximation to all entries in
##  a list or matrices or ...
InstallOtherMethod(DecimalApproximation, ["IsList", "IsPosInt"],
function(l, n)
  return List(l, a-> DecimalApproximation(a, n));
end);

###########################################################################
##  
##  <#GAPDoc Label="TrulyLessDecimal">
##  <ManSection >
##  <Func Arg="a, b" Name="TrulyLessDecimal" />
##  <Returns><K>true</K>, <K>false</K> or <K>fail</K></Returns>
##  <Description>
##  The arguments  <A>a</A> and <A>b</A>  must be decimal  approximations of
##  real numbers.  Recall that this means  that they are real  numbers which
##  are only  specified by  an interval of  rational numbers.  This function
##  returns  <K>fail</K> if  the  intervals overlap.  It returns  <K>true</K>
##  if  all  numbers  in  the  interval  specifying  <A>a</A>  are  strictly
##  smaller than all numbers in  the interval specifying <A>b</A>. Otherwise
##  <K>false</K> is returned.
##  
##  <Example>
##  gap> a := SqrtDecimalApproximation(2,30);
##  1.41421356237309504880168872421
##  gap> b := SqrtDecimalApproximation(3,20);
##  1.7320508075688772935
##  gap> TrulyLessDecimal(a,b);      
##  true
##  gap> TrulyLessDecimal(a^2,b^2-1);
##  fail
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>


##  \< for decimal real numbers, gives `fail' when l < r but 
##  l + Epsilon(l) >= r - Epsilon(r)  (or the other way round)
BindGlobal("TrulyLessDecimal", function(l, r)
  local   pl,  pr;
  if IsInfinity(r!.Epsilon) or IsInfinity(l!.Epsilon) then
    return fail;
  fi;
  pl := l!.Precision;
  pr := r!.Precision;
  if pl < pr then
    r := DecimalApproximation(r, pl);
  elif pr < pl then
    l := DecimalApproximation(l, pr);
    pl := l!.Precision;
  fi;
  if l!.Mantissa + l!.Epsilon < r!.Mantissa - r!.Epsilon then
    return true;
  elif l!.Mantissa - l!.Epsilon >= r!.Mantissa + r!.Epsilon then
    return false;
  else
    return fail;
  fi;
end);

###########################################################################
##  
##  <#GAPDoc Label="HasPositiveRealPartCyc">
##  <ManSection >
##  <Func Arg="c" Name="HasPositiveRealPartCyc" />
##  <Returns><K>true</K> or <K>false</K></Returns>
##  <Description>
##  The argument <A>c</A> must be a cyclotomic number. This function returns
##  true if the real part of this number is greater than zero. <P/>
##  
##  The algorithm  is to compute  decimal approximations of the  number with
##  growing precision until the question can be decided. <P/>
##  
##  (Recall that in <Package>GAP</Package> cyclotomic numbers are considered
##  with  a  well defined  embedding  into  the  complex numbers,  see  <Ref
##  Oper="DecimalApproximation" />.)
##  
##  <Example>
##  gap> HasPositiveRealPartCyc(0);
##  false
##  gap> HasPositiveRealPartCyc(E(7));  
##  true
##  gap> HasPositiveRealPartCyc(E(3));
##  false
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##  
BindGlobal("HasPositiveRealPartCyc", function(x)
  local   pre,  a;
  if IsRat(x) then 
    return x > 0;
  fi;
  pre := 6;
  a := RealPartCycDecimalApproximation(x, pre);
  if a!.Mantissa = 0 and a!.Epsilon = 0 then
    return false;
  fi;
  while a!.Epsilon >= AbsInt(a!.Mantissa) do
    pre := 3 * pre;
    a := RealPartCycDecimalApproximation(x, pre);
  od;
  return IsPosInt(a!.Mantissa);
end);

