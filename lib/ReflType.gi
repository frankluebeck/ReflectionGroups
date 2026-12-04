############################################################################
##
#W  ReflType.gi           GAP package ReflectionGroups          Frank Lübeck
##
##  The files ReflType.g{d,i} contain functions for the classification types
##  of (finite and affine) Coxeter groups and other reflection groups, and
##  the access to data collections via these types.
##
##  The recognition of finite types is a translation of the corresponding
##  code by Jean Michel in CHEVIE for GAP 3.
##

###########################################################################
##
##  <#GAPDoc Label="ReflectionTypeRecords">
##  <Subsection Label="ss:TypeRecords">
##  <Heading>Reflection types</Heading>
##  The isomorphism type of a reflection group or of a Cartan matrix is
##  described by a <E>reflection type</E> (returned by the functions below),
##  this is a list of records, one
##  for each irreducible component, with the following components:
##  <List>
##  <Mark><C>series</C></Mark>
##  <Item>a string like <C>"A"</C>, <C>"B"</C>, ..., <C>"I"</C> for the
##  series of the classification of finite Coxeter groups, or <C>"ST"</C>
##  for the finite irreducible complex reflection groups which are not 
##  Coxeter groups,</Item>
##  <Mark><C>rank</C></Mark>
##  <Item>the rank of the component,</Item>
##  <Mark><C>indices</C></Mark>
##  <Item>the list of the positions of the generators of this component,
##  in the standard ordering of the generators of this type (this 
##  numbering is shown by <Ref Oper="PrintDiagram"/>),</Item>
##  <Mark><C>cartanType</C></Mark>
##  <Item>(bound only for the series <C>"B"</C>, <C>"F"</C>, <C>"G"</C> and
##  for <C>"I"</C> with even <C>bond</C>) the ratio of the lengths of the
##  two orbits of roots; it is 2 for type <M>B_n</M>, 1 for type
##  <M>C_n</M> (which has series <C>"B"</C>), 1 for <M>F_4</M> and
##  <M>G_2</M>, and <C>ER(2)</C> or <C>ER(3)</C> for the symmetric Cartan
##  matrices,</Item>
##  <Mark><C>bond</C></Mark>
##  <Item>(bound only for series <C>"I"</C>) the order <M>m</M> of the
##  product of the two generators in type <M>I_2(m)</M>,</Item>
##  <Mark><C>affine</C></Mark>
##  <Item>(bound only for components of affine Weyl groups) <K>true</K>.
##  In this case the series is one of <C>"A"</C>, <C>"B"</C>, <C>"C"</C>,
##  <C>"D"</C>, <C>"E"</C>, <C>"F"</C>, <C>"G"</C>, the rank is the rank
##  of the corresponding finite Weyl group (one less than the number of
##  generators) and the last entry of <C>indices</C> is the position of the
##  additional generator of the affine Weyl group,</Item>
##  <Mark><C>tilde</C></Mark>
##  <Item>(bound only for some components of reflection subgroups) 
##  <K>true</K> if the component consists of short roots of a component of
##  the reflection parent with two root lengths, see <Ref 
##  Attr="RootLengths"/>,</Item>
##  <Mark><C>ST</C></Mark>
##  <Item>(bound only for series <C>"ST"</C>) the Shephard-Todd number 
##  <M>n</M> for the exceptional group <M>G_n</M>,</Item>
##  <Mark><C>p</C>, <C>q</C></Mark>
##  <Item>(bound only for series <C>"ST"</C>) for the group <M>G(p,q,r)</M>
##  (then the rank is <M>r</M>), see <Ref Func="ComplexReflectionGroup"
##  Label="for a Shephard-Todd number"/>.</Item>
##  </List>
##  The types of reflection cosets are described by records of a different 
##  form, see <Ref Meth="ReflectionType" Label="for reflection cosets"/>.
##  </Subsection>
##  <#/GAPDoc>
##

###########################################################################
##
##  <#GAPDoc Label="ReflectionTypeFromArgs">
##  <ManSection >
##  <Func Arg="series, rank[, more][, series2, rank2 ...]"
##        Name="ReflectionTypeFromArgs" />
##  <Meth Arg="t" Name="CartanMatrix" Label="for reflection types"/>
##  <Meth Arg="series, rank[, more]" Name="CartanMatrix"
##        Label="for series and rank"/>
##  <Returns>a reflection type, a Cartan matrix</Returns>
##  <Description>
##  <Ref Func="ReflectionTypeFromArgs"/> translates a sequence of arguments
##  describing a direct product of irreducible finite Coxeter groups into
##  a reflection type (see <Ref Subsect="ss:TypeRecords"/>). The
##  arguments are: a series and a rank, for the
##  series <C>"I"</C> the rank 2 followed by the bond, for the series
##  <C>"B?"</C>, <C>"F?"</C>, <C>"G?"</C> followed by the
##  <C>cartanType</C>, <C>"I?"</C> followed by the bond and the
##  <C>cartanType</C>. Furthermore, the series <C>"C"</C>, <C>"Bsym"</C>,
##  <C>"Fsym"</C>, <C>"Gsym"</C>, <C>"Isym"</C> are allowed.
##  <P/>
##
##  <Ref Meth="CartanMatrix" Label="for reflection types"/> returns the
##  Cartan matrix for a reflection type <A>t</A> or a single record of
##  such a type. It can also be called with the same arguments as
##  <Ref Func="ReflectionTypeFromArgs"/> for one irreducible component.
##  <Example>
##  gap> t := ReflectionTypeFromArgs("B", 3, "I", 2, 5);
##  [ rec( cartanType := 2, indices := [ 1 .. 3 ], rank := 3, series := "B" ), 
##    rec( bond := 5, indices := [ 4, 5 ], rank := 2, series := "I" ) ]
##  gap> CartanMatrix(t[1]);
##  [ [ 2, -2, 0 ], [ -1, 2, -1 ], [ 0, -1, 2 ] ]
##  gap> CartanMatrix("G", 2);
##  [ [ 2, -1 ], [ -3, 2 ] ]
##  gap> CartanMatrix("Gsym", 2);
##  [ [ 2, E(12)^7-E(12)^11 ], [ E(12)^7-E(12)^11, 2 ] ]
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
InstallGlobalFunction(ReflectionTypeFromArgs, function(arg...)
  local res, shift, s, t;
  res := [];
  s := 0;
  shift := function()
    local x;
    x := arg[1];
    arg := arg{[2..Length(arg)]};
    return x;
  end;
  while Length(arg) > 0 do
    if not IsString(arg[1]) or Length(arg) < 2 then
      Error("ReflectionTypeFromArgs: arguments must be pairs of series ",
            "and rank (and further arguments for some series)");
    fi;
    t := rec(series := shift(), rank := shift());
    if t.rank > 0 then
      if t.rank = 1 then
        t.series := "A";
      fi;
      if t.series = "B" then
        t.cartanType := 2;
      elif t.series = "C" then
        t.series := "B";
        t.cartanType := 1;
      elif t.series = "Bsym" then
        t.series := "B";
        t.cartanType := ER(2);
      elif t.series = "B?" then
        t.series := "B";
        t.cartanType := shift();
      elif t.series = "D" and t.rank = 3 then
        t.series := "A";
      elif t.series = "G" then
        t.cartanType := 1;
      elif t.series = "Gsym" then
        t.series := "G";
        t.cartanType := ER(3);
      elif t.series = "G?" then
        t.series := "G";
        t.cartanType := shift();
      elif t.series = "F" then
        t.cartanType := 1;
      elif t.series = "Fsym" then
        t.series := "F";
        t.cartanType := ER(2);
      elif t.series = "F?" then
        t.series := "F";
        t.cartanType := shift();
      elif t.series = "H" and t.rank = 2 then
        t.series := "I";
        t.bond := 5;
      elif t.series = "I" then
        t.bond := shift();
        if t.bond mod 2 = 0 then
          t.cartanType := 1;
        fi;
      elif t.series = "Isym" then
        t.bond := shift();
        t.series := "I";
        t.cartanType := E(2*t.bond) + E(2*t.bond)^-1;
      elif t.series = "I?" then
        t.bond := shift();
        t.series := "I";
        t.cartanType := shift();
      fi;
      if not t.series in ["A", "B", "D", "E", "F", "G", "H", "I"] then
        Error("ReflectionTypeFromArgs: unknown series ", t.series);
      fi;
      t.indices := s + [1..t.rank];
      s := s + t.rank;
      Add(res, t);
    fi;
  od;
  return res;
end);

###########################################################################
##
##  <#GAPDoc Label="TypeData">
##  <ManSection >
##  <Func Arg="t" Name="TypeKeys" />
##  <Func Arg="func, t[, args...]" Name="TypeData" />
##  <Returns>a list of keys, data</Returns>
##  <Description>
##  For a record <A>t</A> describing an irreducible component of a
##  reflection type (see <Ref Subsect="ss:TypeRecords"/>)
##  <Ref Func="TypeKeys"/> returns the list of keys under which data for
##  this type are stored in <C>CHEVIE.DATA</C> (after the key for the
##  functionality). These are the series and the rank, except for series
##  <C>"I"</C> where the bond is used instead of the rank. For the 
##  exceptional complex reflection groups the keys are <C>"ST"</C> and the
##  Shephard-Todd number, for the groups <M>G(p,q,r)</M> the keys are 
##  <C>"imp", p, q, r</C>. <P/>
##
##  <Ref Func="TypeData"/> returns
##  <C>CHEVIE.GetData(<A>func</A>, k1, k2, ..., <A>args...</A>)</C> where
##  <C>[k1, k2, ...] = TypeKeys(<A>t</A>)</C>, see <Ref Func="GetDataTree"/>.
##  <Example>
##  gap> t := ReflectionTypeFromArgs("E", 7, "I", 2, 7);;
##  gap> List(t, TypeKeys);
##  [ [ "E", 7 ], [ "I", 7 ] ]
##  gap> List(t, a-> TypeData("ReflectionDegrees", a));
##  [ [ 2, 6, 8, 10, 12, 14, 18 ], [ 2, 7 ] ]
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
InstallGlobalFunction(TypeKeys, function(t)
  if t.series = "I" then
    return ["I", t.bond];
  elif t.series = "ST" and IsBound(t.ST) then
    return ["ST", t.ST];
  elif t.series = "ST" then
    return ["imp", t.p, t.q, t.rank];
  else
    return [t.series, t.rank];
  fi;
end);

InstallGlobalFunction(TypeData, function(func, t, args...)
  local res;
  res := CallFuncListWrap(CHEVIE.GetData,
                          Concatenation([func], TypeKeys(t), args));
  if Length(res) = 0 then
    return;
  fi;
  return res[1];
end);

##  Cartan matrices for types
BindGlobal("CHEVIE_CartanMatrixFiniteType", function(t)
  if IsBound(t.cartanType) then
    return TypeData("CartanMatrix", t, t.cartanType);
  else
    return TypeData("CartanMatrix", t);
  fi;
end);

###########################################################################
##
##  <#GAPDoc Label="HighestRootCorootCartanMatrix">
##  <ManSection >
##  <Func Arg="C" Name="HighestRootCorootCartanMatrix" />
##  <Returns>a list of two vectors</Returns>
##  <Description>
##  For the Cartan matrix <A>C</A> of a finite irreducible Weyl group this
##  function returns the highest root and the corresponding coroot, in the
##  bases of simple roots and simple coroots, respectively. (The coroot 
##  is the highest short coroot, it is not the highest coroot if there are
##  two root lengths.)
##  <Example>
##  gap> HighestRootCorootCartanMatrix(CartanMatrix("B", 3));
##  [ [ 2, 2, 1 ], [ 1, 2, 1 ] ]
##  gap> HighestRootCorootCartanMatrix(CartanMatrix("G", 2));
##  [ [ 2, 3 ], [ 2, 1 ] ]
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
##  highest root of finite irreducible crystallographic type and its coroot,
##  in the bases of simple roots and coroots
BindGlobal("HighestRootCorootCartanMatrix", function(C)
  local n, W, N;
  n := Length(C);
  W := CoxeterGroupPermutingRoots(IdentityMat(n), C);
  N := NrPositiveRoots(W);
  return [RootsBySimples(W)[N], CorootsBySimples(W)[N]];
end);

##  extended Cartan matrix for affine type, the last row and column
##  correspond to the negative of the highest root
BindGlobal("AffineCartanMatrix", function(C)
  local n, th, res, i;
  n := Length(C);
  th := HighestRootCorootCartanMatrix(C);
  res := List(C, ShallowCopy);
  for i in [1..n] do
    Add(res[i], -C[i]*th[1]);
  od;
  Add(res, Concatenation(-th[2]*C, [2]));
  return res;
end);

InstallOtherMethod(CartanMatrix, "for an irreducible reflection type",
                   [IsRecord],
function(t)
  local tt;
  if IsBound(t.affine) and t.affine = true then
    tt := ShallowCopy(t);
    Unbind(tt.affine);
    if tt.series = "C" then
      tt.series := "B";
      tt.cartanType := 1;
    elif tt.series = "B" then
      tt.cartanType := 2;
    fi;
    return AffineCartanMatrix(CHEVIE_CartanMatrixFiniteType(tt));
  fi;
  return CHEVIE_CartanMatrixFiniteType(t);
end);

InstallOtherMethod(CartanMatrix, "for a reflection type", [IsList],
function(type)
  local n, res, t;
  if Length(type) = 0 then
    return [];
  fi;
  if IsString(type[1]) then
    return CartanMatrix(CallFuncList(ReflectionTypeFromArgs, type));
  fi;
  n := Sum(type, t-> Length(t.indices));
  res := NullMat(n, n);
  for t in type do
    res{t.indices}{t.indices} := CartanMatrix(t);
  od;
  return res;
end);

InstallOtherMethod(CartanMatrix, "for series and rank", [IsString, IsInt],
function(s, r)
  return CartanMatrix([s, r]);
end);
InstallOtherMethod(CartanMatrix, "for series, rank and more",
                   [IsString, IsInt, IsObject],
function(s, r, x)
  return CartanMatrix([s, r, x]);
end);

###########################################################################
##
##  <#GAPDoc Label="ReflectionTypeCartanMatrix">
##  <ManSection >
##  <Func Arg="C" Name="ReflectionTypeCartanMatrix" />
##  <Attr Arg="W" Name="ReflectionType" />
##  <Returns>a reflection type or <K>fail</K></Returns>
##  <Func Arg="C" Name="AffineCartanMatrix" />
##  <Returns>a Cartan matrix</Returns>
##  <Description>
##  For a Cartan matrix <A>C</A> (see <Ref Func="IsCartanMatrix"/>)
##  <Ref Func="ReflectionTypeCartanMatrix"/> returns the reflection type
##  (see <Ref Subsect="ss:TypeRecords"/>) if all irreducible components
##  of <A>C</A> are of finite or affine type, and <K>fail</K> otherwise.
##  For the irreducible components of finite type the <C>indices</C> are
##  given in the standard ordering of the generators of the type, the
##  affine components are recognized from their Coxeter graph.
##  <P/>
##
##  For a group <A>W</A> with simple roots (see <Ref Filt="CanSimpleRoots"/>)
##  the attribute <Ref Attr="ReflectionType"/> returns the reflection type
##  of its Cartan matrix. For a group with Coxeter generators but without
##  simple roots the type of its Coxeter matrix is returned (here types
##  <M>B_n</M> and <M>C_n</M> are not distinguished).
##  <P/>
##  For the Cartan matrix <A>C</A> of a finite irreducible Weyl group
##  <Ref Func="AffineCartanMatrix"/> returns the Cartan matrix of the
##  corresponding affine Weyl group, where the additional last row and
##  column correspond to the negative of the highest root.
##  <Example>
##  gap> C := CartanMatrix("E", 6);;
##  gap> p := (1,4,2,6)(3,5);;
##  gap> C := List(Permuted(C, p), r-> Permuted(r, p));;
##  gap> ReflectionTypeCartanMatrix(C);
##  [ rec( indices := [ 1, 6, 3, 2, 5, 4 ], rank := 6, series := "E" ) ]
##  gap> C := CartanMatrix(ReflectionTypeFromArgs("B", 2, "G", 2));;
##  gap> C := AffineCartanMatrix(C{[3,4]}{[3,4]});
##  [ [ 2, -1, -1 ], [ -3, 2, 0 ], [ -1, 0, 2 ] ]
##  gap> W := CoxeterGroup([[2,-1,0],[-3,2,-1],[0,-1,2]]);;
##  gap> ReflectionType(W);
##  [ rec( affine := true, indices := [ 2, 1, 3 ], rank := 2, series := "G" ) ]
##  gap> ReflectionTypeCartanMatrix([[2,-2],[-2,2]]);
##  [ rec( affine := true, indices := [ 1, 2 ], rank := 1, series := "A" ) ]
##  gap> ReflectionTypeCartanMatrix([[2,-1,-1],[-1,2,-2],[-1,-1,2]]);
##  fail
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
InstallGlobalFunction(CHEVIE_TwoTree, function(m)
  local r, line, branch, l, p, tmp, keys;
  r := Length(m);
  line := [1];
  branch := function(x)
    repeat
      x := PositionProperty([1..r], i-> m[x][i] <> 0 and not i in line);
      if x <> fail then
        Add(line, x);
      fi;
    until x = fail;
  end;
  branch(1);
  l := Length(line);
  branch(1);
  line := line{Concatenation([Length(line),Length(line)-1..l+1], [1..l])};
  l := Length(line);
  if ForAny([1..l], i-> ForAny([1..i-2], j-> m[line[j]][line[i]] <> 0)) then
    return fail;
  fi;
  if l = r then
    return line;
  fi;
  p := Difference([1..r], line);
  p := PositionProperty(line, x-> ForAny(m[x]{p}, i-> i <> 0));
  branch(line[p]);
  if Length(line) <> r then
    return fail;
  fi;
  tmp := line[p];
  line := [line{[p-1,p-2..1]}, line{[p+1..l]}, line{[l+1..r]}];
  keys := List(line, Length);
  SortParallel(keys, line);
  return Concatenation([tmp], line);
end);

##  comparison of real cyclotomic numbers
BindGlobal("CHEVIE_RealGreater", function(a, b)
  if IsRat(a) and IsRat(b) then
    return a > b;
  fi;
  return a <> b and HasPositiveRealPartCyc(a - b);
end);

###########################################################################
##
##  <#GAPDoc Label="FiniteTypeIrreducibleCartanMatrix">
##  <ManSection >
##  <Func Arg="C" Name="FiniteTypeIrreducibleCartanMatrix" />
##  <Func Arg="C" Name="AffineTypeIrreducibleCartanMatrix" />
##  <Returns>a record or <K>fail</K></Returns>
##  <Description>
##  For an irreducible Cartan matrix <A>C</A> these functions return the 
##  record describing its type (see <Ref Subsect="ss:TypeRecords"/>) if 
##  <A>C</A> is of finite or affine type, respectively, and <K>fail</K> 
##  otherwise. These are the functions used by <Ref 
##  Func="ReflectionTypeCartanMatrix"/> for the irreducible components.
##  <Example>
##  gap> C := CartanMatrix("F", 4);;
##  gap> FiniteTypeIrreducibleCartanMatrix(C);
##  rec( cartanType := 1, indices := [ 1, 2, 3, 4 ], rank := 4, series := "F" )
##  gap> AffineTypeIrreducibleCartanMatrix(C);
##  fail
##  gap> C := AffineCartanMatrix(C);;
##  gap> FiniteTypeIrreducibleCartanMatrix(C);
##  fail
##  gap> AffineTypeIrreducibleCartanMatrix(C);
##  rec( affine := true, indices := [ 1, 2, 3, 4, 5 ], rank := 4, series := "F" )
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
##  type of an irreducible Cartan matrix of finite type, or fail
BindGlobal("FiniteTypeIrreducibleCartanMatrix", function(m)
  local r, l, t, m1, co, rev, x, tmp;
  r := Length(m);
  l := CHEVIE_TwoTree(m);
  if l = fail then
    return fail;
  fi;
  t := rec(rank := r);
  if not IsList(l[Length(l)]) then
    # a line: types A, B, C, F, G, H, I
    m1 := m{l}{l};
    co := i-> m1[i][i+1]*m1[i+1][i];
    rev := function()
      l := Reversed(l);
      m1 := m{l}{l};
    end;
    if r = 1 then
      t.series := "A";
    elif r = 2 then
      if co(1) = 1 then
        t.series := "A";
      elif co(1) = 2 then
        t.series := "B";
        # B2 preferred to C2
        if m1[1][2] = -1 or
           (m1[1][2] <> -2 and CHEVIE_RealGreater(m1[2][1], m1[1][2])) then
          rev();
        fi;
        t.cartanType := -m1[1][2];
      elif co(1) = 3 then
        t.series := "G";
        if m1[1][2] <> -1 and CHEVIE_RealGreater(m1[2][1], m1[1][2]) then
          rev();
        fi;
        t.cartanType := -m1[1][2];
      else
        x := Conductor(co(1));
        if m1[2][1] = -1 or
           (m1[1][2] <> -1 and CHEVIE_RealGreater(m1[2][1], m1[1][2])) then
          rev();
        fi;
        if co(1) = 2 + E(x) + E(x)^-1 then
          t.bond := x;
        else
          t.bond := 2*x;
        fi;
        if t.bond = 1 then
          return fail;
        fi;
        t.series := "I";
        if t.bond mod 2 = 0 then
          t.cartanType := -m1[1][2];
        fi;
      fi;
    else
      if co(r-1) <> 1 then
        rev();
      fi;
      if co(1) = 1 then
        if co(2) = 1 then
          t.series := "A";
        elif r <> 4 then
          return fail;
        else
          if CHEVIE_RealGreater(m1[3][2], m1[2][3]) then
            rev();
          fi;
          t.series := "F";
          t.cartanType := -m1[2][3];
        fi;
      elif co(1) = 2 then
        t.series := "B";
        t.cartanType := -m1[1][2];
      elif not r in [3,4] then
        return fail;
      elif co(1) = (3+ER(5))/2 then
        t.series := "H";
      else
        return fail;
      fi;
    fi;
    t.indices := l;
  else
    tmp := l[1];
    l := l{[2..Length(l)]};
    if Length(l[2]) = 1 then
      t.series := "D";
      t.indices := Concatenation(l[1], l[2], [tmp], l[3]);
    elif r in [6..8] then
      t.series := "E";
      t.indices := Concatenation([l[2][2], l[1][1], l[2][1], tmp], l[3]);
    else
      return fail;
    fi;
  fi;
  # countercheck that we get the matrix from the type
  if CHEVIE_CartanMatrixFiniteType(t) <> m{t.indices}{t.indices} then
    return fail;
  fi;
  return t;
end);

##  type of an irreducible Cartan matrix of affine type, or fail
##  (only the Coxeter matrix is used: we remove a node such that the rest is
##  of finite type, and compare with the standard affine diagrams)
BindGlobal("AffineTypeIrreducibleCartanMatrix", function(m)
  local r, coxm, k, rest, tt, cands, ind, t, ser;
  r := Length(m);
  coxm := CoxeterMatrixCartanMatrix(m);
  if ForAny(Flat(coxm), a-> not a in [0, 1, 2, 3, 4, 6]) then
    return fail;
  fi;
  for k in [r, r-1..1] do
    rest := Difference([1..r], [k]);
    tt := ReflectionTypeCartanMatrix(
                    CartanMatrixCoxeterMatrix(coxm{rest}{rest}));
    if tt <> fail and Length(tt) = 1 and
       tt[1].series in ["A", "B", "D", "E", "F", "G"] then
      tt := tt[1];
      ind := rest{tt.indices};
      ser := tt.series;
      # the candidates: for B both B and C, for F and G both orientations
      if ser = "B" and tt.rank > 2 then
        cands := [["B", ind], ["C", ind]];
      elif ser = "B" then
        cands := [["C", ind], ["C", Reversed(ind)]];
      elif ser in ["F", "G"] then
        cands := [[ser, ind], [ser, Reversed(ind)]];
      else
        cands := [[ser, ind]];
      fi;
      for ind in cands do
        t := rec(series := ind[1], rank := r-1, affine := true,
                 indices := Concatenation(ind[2], [k]));
        if CoxeterMatrixCartanMatrix(CartanMatrix(t)) =
           coxm{t.indices}{t.indices} then
          return t;
        fi;
      od;
    fi;
  od;
  return fail;
end);

InstallGlobalFunction(ReflectionTypeCartanMatrix, function(C)
  local res, s, m, t;
  res := [];
  for s in CoxeterComponentsCartanMatrix(C) do
    m := C{s}{s};
    t := FiniteTypeIrreducibleCartanMatrix(m);
    if t = fail then
      t := AffineTypeIrreducibleCartanMatrix(m);
    fi;
    if t = fail then
      return fail;
    fi;
    t.indices := s{t.indices};
    Add(res, t);
  od;
  return res;
end);

InstallOtherMethod(ReflectionType, "for a Cartan matrix", [IsMatrix],
                   ReflectionTypeCartanMatrix);

###########################################################################
##
##  <#GAPDoc Label="RootLengths">
##  <ManSection >
##  <Attr Arg="W" Name="RootLengths" />
##  <Returns>a list of rationals</Returns>
##  <Description>
##  For a finite Coxeter group <A>W</A> in <Ref Filt="IsPermutingRoots"/>
##  with rational Cartan matrix this returns a list with the squared lengths
##  of the roots <C>Roots(<A>W</A>)</C> with respect to a <A>W</A>-invariant
##  scalar product, normalized such that the short roots in each
##  irreducible component have length 1. (For non-rational Cartan matrices
##  all lengths are 1.)
##  <P/>
##  A component of type <M>A_n</M> or
##  <M>D_n</M> of a reflection subgroup which consists of short roots of a
##  component with two root lengths of the reflection parent, has the
##  component <C>tilde := true</C> in its type record, its name starts with
##  <C>"~"</C>.
##  <P/>
##  Furthermore, a component of type <M>B_2 = C_2</M> of a reflection 
##  subgroup which lies in a component of type <M>B_l</M> or <M>C_l</M> 
##  with <M>l > 2</M> of the reflection parent gets the same 
##  <C>cartanType</C> as this component, that is, it is of type <M>B_2</M>
##  or <M>C_2</M>, respectively. (Otherwise type <M>B_2</M> is used.)
##  <Example><![CDATA[
##  gap> ReflectionName(ReflectionSubgroup(CoxeterGroup("B", 4), [1, 2]));
##  "B2"
##  gap> ReflectionName(ReflectionSubgroup(CoxeterGroup("C", 4), [1, 2]));
##  "C2"
##  gap> ReflectionName(ReflectionSubgroup(CoxeterGroup("C", 4), [2, 3]));
##  "~A2"
##  gap> W := CoxeterGroup("G", 2);;
##  gap> RootLengths(W);
##  [ 3, 1, 1, 1, 3, 3, 3, 1, 1, 1, 3, 3 ]
##  gap> W := CoxeterGroup("F", 4);;
##  gap> ReflectionName(ReflectionSubgroup(W, [3, 4]));
##  "~A2"
##  gap> ReflectionName(ReflectionSubgroup(W, [1, 2, 16]));
##  "A3"
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
InstallMethod(RootLengths, ["CanSimpleRoots and IsPermutingRoots"],
function(W)
  local C, n, len, comp, c, todo, i, j, m, rep;
  C := CartanMatrix(W);
  n := Length(C);
  len := ListWithIdenticalEntries(n, 1);
  if ForAll(C, r-> ForAll(r, IsRat)) then
    for comp in CoxeterComponentsCartanMatrix(C) do
      # (a_j,a_j)/(a_i,a_i) = C[i][j]/C[j][i] for adjacent i,j
      c := [comp[1]];
      for i in c do
        for j in comp do
          if not j in c and C[i][j] <> 0 then
            len[j] := len[i] * C[i][j] / C[j][i];
            Add(c, j);
          fi;
        od;
      od;
      m := Minimum(len{comp});
      len{comp} := len{comp} / m;
    od;
  fi;
  rep := RootOrbitRepresentatives(W);
  return List(rep, i-> len[i]);
end);

###########################################################################
##
##  <#GAPDoc Label="PositionsHighestRoots">
##  <ManSection >
##  <Attr Arg="W" Name="PositionsHighestRoots" />
##  <Attr Arg="W" Name="PositionsHighestCoroots" />
##  <Attr Arg="W" Name="PositionsHighestShortRoots" />
##  <Returns>a list of positions of roots</Returns>
##  <Description>
##  Let <A>W</A> be a finite Coxeter group in <Ref 
##  Filt="IsPermutingRoots"/>. These attributes return lists with one entry
##  for each irreducible component of <A>W</A>, in the ordering of the 
##  components in <C>ReflectionType(<A>W</A>)</C>. 
##  <P/>
##  The entries of <Ref Attr="PositionsHighestRoots"/> are the positions in
##  <C>Roots(<A>W</A>)</C> of the highest roots of the components, that is 
##  the positive roots of maximal height (see <Ref 
##  Func="RootsCartanMatrix"/>). 
##  The entries of <Ref Attr="PositionsHighestCoroots"/> are the positions 
##  <C>i</C> such that <C>Coroots(<A>W</A>)[i]</C> is the highest coroot 
##  of the component; this is the coroot of the highest short root (see 
##  <Ref Attr="RootLengths"/>), therefore <Ref 
##  Attr="PositionsHighestShortRoots"/> is a synonym for <Ref 
##  Attr="PositionsHighestCoroots"/>. If all roots of a component have the 
##  same length, then the highest root and the highest coroot have the 
##  same position.
##  <P/>
##  For crystallographic components (that is, with integer Cartan matrix)
##  the highest root and the highest short root are unique. For other 
##  components the last root of the component in the ordering of the 
##  positive roots is used (as described in <Ref 
##  Func="RootsCartanMatrix"/>).
##  <Example><![CDATA[
##  gap> W := CoxeterGroup("B", 3, "A", 2);;
##  gap> PositionsHighestRoots(W); PositionsHighestCoroots(W);
##  [ 12, 8 ]
##  [ 10, 8 ]
##  gap> RootsBySimples(W){PositionsHighestRoots(W)};
##  [ [ 2, 2, 1, 0, 0 ], [ 0, 0, 0, 1, 1 ] ]
##  gap> PositionsHighestShortRoots(W);
##  [ 10, 8 ]
##  gap> RootsBySimples(W){PositionsHighestShortRoots(W)};
##  [ [ 1, 1, 1, 0, 0 ], [ 0, 0, 0, 1, 1 ] ]
##  gap> CorootsBySimples(W){PositionsHighestCoroots(W)};
##  [ [ 1, 2, 2, 0, 0 ], [ 0, 0, 0, 1, 1 ] ]
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
##  the last positive root in each component (only short roots if 'short'
##  is true)
BindGlobal("CHEVIE_PositionsLastRootsComponents", function(W, short)
  local N, rbs, len, res, t, J, pos, m, i;
  N := NrPositiveRoots(W);
  rbs := RootsBySimples(W);
  if short then
    len := RootLengths(W);
  fi;
  res := [];
  for t in ReflectionType(W) do
    J := Difference([1..Length(rbs[1])], t.indices);
    pos := Filtered([1..N], i-> IsZero(rbs[i]{J}));
    if short then
      m := Minimum(len{pos});
      pos := Filtered(pos, i-> len[i] = m);
    fi;
    Add(res, Maximum(pos));
  od;
  return res;
end);

InstallMethod(PositionsHighestRoots, ["CanSimpleRoots and IsPermutingRoots"],
W-> CHEVIE_PositionsLastRootsComponents(W, false));

InstallMethod(PositionsHighestCoroots, 
        ["CanSimpleRoots and IsPermutingRoots"],
W-> CHEVIE_PositionsLastRootsComponents(W, true));

InstallMethod(ReflectionType, "for groups with simple roots",
              [CanSimpleRoots],
function(W)
  local res, P, len, inc, ptype, t, p, b;
  if NrGeneratingRoots(W) = 0 then
    return [];
  fi;
  res := ReflectionTypeCartanMatrix(CartanMatrix(W));
  if res <> fail and HasReflectionParent(W) and IsPermutingRoots(W) then
    P := ReflectionParent(W);
    len := RootLengths(P);
    inc := GeneratingRootsInclusion(W);
    ptype := ReflectionType(P);
    for t in res do
      # the component of the parent containing this component
      p := RootOrbitRepresentatives(P)[inc[t.indices[1]]];
      b := First(ptype, a-> p in a.indices);
      # mark components of short roots
      if t.series in ["A", "D"] and len[p] = 1 and Maximum(len) > 1 and
         b.series in ["B", "F", "G"] then
        t.tilde := true;
      fi;
      # a component B2 = C2 in a parent component of type B_l or C_l 
      # (l > 2) gets the same cartanType as the parent component
      if t.series = "B" and t.rank = 2 and b.series = "B" and b.rank > 2 
         and IsBound(b.cartanType) and b.cartanType in [1, 2] and
         IsBound(t.cartanType) and t.cartanType in [1, 2] and
         t.cartanType <> b.cartanType then
        t.indices := Reversed(t.indices);
        t.cartanType := b.cartanType;
      fi;
    od;
  fi;
  return res;
end);

InstallMethod(ReflectionType, "for groups with Coxeter generators",
              [CanCoxeterGenerators],
function(W)
  if Length(CoxeterGenerators(W)) = 0 then
    return [];
  fi;
  return ReflectionTypeCartanMatrix(
                       CartanMatrixCoxeterMatrix(CoxeterMatrix(W)));
end);

###########################################################################
##
##  <#GAPDoc Label="ReflectionName">
##  <ManSection >
##  <Oper Arg="W" Name="ReflectionName" />
##  <Returns>a string</Returns>
##  <Description>
##  For a group <A>W</A> with known reflection type, or a reflection type or
##  a record of a reflection type (see <Ref Subsect="ss:TypeRecords"/>) this
##  returns a string with the name of the type.
##  The names of irreducible components are joined by <C>"x"</C>, the names 
##  of affine types are of the form <C>"Aff(A2)"</C>. 
##  <P/>
##  The components of short roots in reflection subgroups are marked by 
##  <C>"~"</C>, see <Ref Attr="RootLengths"/>. The name does not contain
##  the positions of the generators of components of reflection subgroups, 
##  use <Ref Attr="GeneratingRootsInclusion"/> for this information.
##  <P/>
##  With the option <C>TeX</C> the name is given in &TeX; notation, with
##  the option <C>arg</C> the corresponding arguments for
##  <Ref Func="CoxeterGroup" Label="for series and rank"/> are returned.
##  <Example>
##  gap> W := CoxeterGroup("B", 3, "Gsym", 2, "I", 2, 7);;
##  gap> ReflectionName(W);
##  "B3xGsym2xI2(7)"
##  gap> ReflectionName(W : TeX);
##  "B_3\\times G_{\\hbox{sym}2}\\times I_2(7)"
##  gap> ReflectionName(W : arg);
##  "\"B\",3,\"Gsym\",2,\"I\",2,7"
##  gap> ReflectionName(ReflectionTypeCartanMatrix([[2,-2],[-2,2]]));
##  "Aff(A1)"
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
BindGlobal("CHEVIE_NameOptions", function()
  return rec(TeX := ValueOption("TeX") = true,
             arg := ValueOption("arg") = true);
end);

InstallMethod(ReflectionName, "for an irreducible reflection type",
              [IsRecord],
function(t)
  local opt, r;
  opt := CHEVIE_NameOptions();
  if IsBound(t.affine) and t.affine = true then
    if opt.TeX then
      return Concatenation("\\mathrm{Aff}(", t.series, "_", 
                           TeXBracket(t.rank), ")");
    else
      return Concatenation("Aff(", t.series, String(t.rank), ")");
    fi;
  fi;
  if IsBound(t.tilde) and t.tilde = true and not opt.arg then
    if opt.TeX then
      r := "\\tilde ";
    else
      r := "~";
    fi;
  else
    r := "";
  fi;
  if IsBound(t.cartanType) then
    return Concatenation(r, TypeData("ReflectionName", t, opt, t.cartanType));
  else
    return Concatenation(r, TypeData("ReflectionName", t, opt));
  fi;
end);

InstallMethod(ReflectionName, "for a reflection type", [IsList],
function(type)
  local opt, sep;
  opt := CHEVIE_NameOptions();
  if Length(type) = 0 then
    if opt.arg then
      return "";
    else
      return "A0";
    fi;
  fi;
  if opt.TeX then
    sep := "\\times ";
  elif opt.arg then
    sep := ",";
  else
    sep := "x";
  fi;
  return JoinStringsWithSeparator(List(type, ReflectionName), sep);
end);

InstallMethod(ReflectionName, "for reflection groups", 
              [CanGeneratingReflections],
function(W)
  local type;
  type := ReflectionType(W);
  if type = fail then
    return fail;
  fi;
  return ReflectionName(type);
end);

###########################################################################
##
##  <#GAPDoc Label="PrintDiagram">
##  <ManSection >
##  <Oper Arg="W" Name="PrintDiagram" />
##  <Returns>nothing</Returns>
##  <Description>
##  For a group <A>W</A> with known reflection type this prints the
##  Dynkin diagrams (or Coxeter diagrams) of the irreducible components,
##  the nodes are labeled by <Ref Attr="GeneratingReflectionsInclusion"/>
##  (that is by the positions of the generating reflections in the list of
##  reflections of the reflection parent, if <A>W</A> has one, otherwise
##  by <C>1, 2, ...</C>).
##  The argument can also be a reflection type (see
##  <Ref Subsect="ss:TypeRecords"/>), then the nodes are labeled by the
##  indices.
##  <P/>
##  For an affine component (for which the name has the form 
##  <C>"Aff(A2)"</C>) the diagram of the finite part is printed
##  followed by a line which describes the additional node.
##  <Example><![CDATA[
##  gap> W := CoxeterGroup("E", 6, "B", 3, "H", 3);;
##  gap> PrintDiagram(W);
##  E6         2
##             |
##     1 - 3 - 4 - 5 - 6
##  B3 7 <=< 8 - 9
##  H3    5
##     10 - 11 - 12
##  gap> PrintDiagram(ReflectionType(CoxeterGroup(AffineCartanMatrix(
##  >                                        CartanMatrix("D", 5)))));
##  Aff(D5) 1
##           \
##            3 - 4 - 5
##           /
##          2
##           and node 6 joined to 4
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
BindGlobal("CHEVIE_PrintDiagramComponent", function(t, labels)
  local tt, title, coxm, n, nb, a;
  if IsBound(t.affine) and t.affine = true then
    title := ReflectionName(t);
    tt := ShallowCopy(t);
    Unbind(tt.affine);
    n := Length(t.indices);
    tt.indices := t.indices{[1..n-1]};
    if tt.series = "C" then
      tt.series := "B";
      tt.cartanType := 1;
    elif tt.series = "B" then
      tt.cartanType := 2;
    fi;
    coxm := CoxeterMatrixCartanMatrix(CartanMatrix(t));
    nb := [];
    for a in [1..n-1] do
      if coxm[n][a] <> 2 then
        if coxm[n][a] = 3 then
          Add(nb, String(labels[tt.indices[a]]));
        elif coxm[n][a] = 0 then
          Add(nb, Concatenation(String(labels[tt.indices[a]]),
                                " (infinite order)"));
        else
          Add(nb, Concatenation(String(labels[tt.indices[a]]),
                                " (order ", String(coxm[n][a]), ")"));
        fi;
      fi;
    od;
    if tt.rank = 1 then
      Print(title, " ", labels[tt.indices[1]], "\n");
    elif IsBound(tt.cartanType) then
      TypeData("PrintDiagram", tt, labels{tt.indices}, title, tt.cartanType);
    else
      TypeData("PrintDiagram", tt, labels{tt.indices}, title);
    fi;
    Print(ListWithIdenticalEntries(Length(title), ' '), "  and node ",
          labels[t.indices[n]], " joined to ",
          JoinStringsWithSeparator(nb, ", "), "\n");
    return;
  fi;
  title := ReflectionName(t);
  if IsBound(t.cartanType) then
    TypeData("PrintDiagram", t, labels{t.indices}, title, t.cartanType);
  else
    TypeData("PrintDiagram", t, labels{t.indices}, title);
  fi;
end);

InstallMethod(PrintDiagram, "for a reflection type", [IsList],
function(type)
  local n, t;
  n := Maximum(Concatenation([0], List(type, t-> Maximum(t.indices))));
  for t in type do
    CHEVIE_PrintDiagramComponent(t, [1..n]);
  od;
end);

InstallMethod(PrintDiagram, "for reflection groups",
              [CanGeneratingReflections],
function(W)
  local type, lab, t;
  type := ReflectionType(W);
  if type = fail then
    Error("PrintDiagram: the reflection type of the group is not known");
  fi;
  lab := GeneratingReflectionsInclusion(W);
  for t in type do
    CHEVIE_PrintDiagramComponent(t, lab);
  od;
end);

###########################################################################
##
##  <#GAPDoc Label="ReflectionDegrees">
##  <ManSection >
##  <Attr Arg="W" Name="ReflectionDegrees" />
##  <Returns>a list of integers</Returns>
##  <Description>
##  For a finite reflection group <A>W</A> with known reflection type this 
##  returns the list of degrees of the basic invariants of <A>W</A> 
##  in its reflection representation. If <A>W</A> has generating roots 
##  this list starts with a <C>1</C> for each dimension of the space of 
##  fixed points of <A>W</A> (that is <C>LieRank(W) - SemisimpleRank(W)</C> 
##  times). Then the degrees of the irreducible components follow, in the 
##  order of the components and of the data (this order is used for other 
##  data, so the list is not sorted).
##  <Example>
##  gap> ReflectionDegrees(CoxeterGroup("E", 6, "B", 3, "H", 3));
##  [ 2, 5, 6, 8, 9, 12, 2, 4, 6, 2, 6, 10 ]
##  gap> W := CoxeterGroupPermutingRoots([[1,-1,0]], [[1,-1,0]]);;
##  gap> ReflectionDegrees(W);
##  [ 1, 1, 2 ]
##  </Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
InstallMethod(ReflectionDegrees, "via reflection type",
              [CanGeneratingReflections],
function(W)
  local type, res;
  type := ReflectionType(W);
  if type = fail or
     ForAny(type, t-> IsBound(t.affine) and t.affine = true) then
    Error("ReflectionDegrees: group must be finite with known type");
  fi;
  res := [];
  if CanGeneratingRoots(W) then
    res := ListWithIdenticalEntries(LieRank(W) - SemisimpleRank(W), 1);
  fi;
  Append(res, Concatenation(List(type, t-> TypeData("ReflectionDegrees", t))));
  return res;
end);

##  finiteness and size for matrix groups in the standard reflection
##  representation
InstallMethod(IsFinite, "for standard reflection groups",
              [IsStandardReflectionGroup],
function(W)
  return IsFiniteCoxeterMatrix(CoxeterMatrix(W));
end);

InstallMethod(Size, "for standard reflection groups",
              [IsStandardReflectionGroup],
function(W)
  if not IsFinite(W) then
    return infinity;
  fi;
  return Product(ReflectionDegrees(W));
end);

##  viewing Coxeter groups with known type
InstallMethod(ViewString, "for Coxeter groups with simple roots",
              [CanSimpleRoots], SUM_FLAGS+2,
function(W)
  local t;
  t := ReflectionType(W);
  if t = fail then
    TryNextMethod();
  fi;
  return Concatenation("<Coxeter group of type ", ReflectionName(t), ">");
end);
