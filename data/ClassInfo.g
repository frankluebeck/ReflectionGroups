############################################################################
##
#W  ClassInfo.g           GAP package ReflectionGroups          Frank Lübeck
##
##  Information about conjugacy classes of irreducible finite reflection
##  groups: a record with components
##    classtext:   words in the generators for representatives (of minimal
##                 length for Coxeter groups)
##    classparams: parameters for the classes
##    classnames:  names (strings, in TeX notation) of the classes
##    orders:      orders of the elements in the classes
##    classes:     sizes of the classes
##  (Translated from the CHEVIE data files for GAP 3 by Meinolf Geck,
##  Frank Lübeck, Jean Michel, Götz Pfeiffer and others. The data for the
##  exceptional groups are in the file ClassInfoExceptional.g.)
##

# very good representatives in the sense of [Geck-Michel] for type A
CHEVIE.AddData("WordClass", "A", function(pi)
  local w, i, l, r;
  w := [];
  i := 0;
  # build alternating cycle for each part
  for l in pi do
    r := l mod 2;
    Append(w, i + Concatenation([1,3..l-1-r], [2,4..l+r-2]));
    i := i + l;
  od;
  return w;
end);

CHEVIE.AddData("ClassInfo", "A", function(n)
  local res;
  res := rec(classparams := Partitions(n+1));
  res.classnames := List(res.classparams, IntListToString);
  res.classtext := List(res.classparams, CHEVIE.RawData("WordClass", "A"));
  res.classes := List(res.classparams, pi-> Factorial(n+1) /
          Product(Collected(pi), a-> a[1]^a[2]*Factorial(a[2])));
  res.orders := List(res.classparams, Lcm);
  return res;
end);

# very good representatives in the sense of [Geck-Michel] for type B
CHEVIE.AddData("WordClass", "B", function(pi)
  local w, i, l, r;
  w := [];
  i := 1;
  # signed cycles in reversed order
  for l in Reversed(pi[2]) do
    Append(w, [i, i-1..2]);
    Append(w, [1..i+l-1]);
    i := i + l;
  od;
  # the unsigned cycles
  for l in pi[1] do
    r := l mod 2;
    Append(w, i + Concatenation([1,3..l-1-r], [2,4..l+r-2]));
    i := i + l;
  od;
  return w;
end);

CHEVIE.AddData("ClassInfo", "B", function(n)
  local res;
  res := CHEVIE.GetData("ClassInfo", "imp", 2, 1, n);
  res.classtext := List(res.classparams, CHEVIE.RawData("WordClass", "B"));
  Unbind(res.centralizers);
  return res;
end);

# arguments: n[, classparams]
CHEVIE.AddData("WordsClassRepresentatives", "D", function(n, param...)
  local res, w, i, pi, l, r;
  if Length(param) > 0 then
    param := List(param[1], a-> List(a, ShallowCopy));
  else
    param := PartitionTuples(n, 2);
  fi;
  res := [];
  # loop over the labels for type B
  for pi in param do
    # take those with an even number of signed parts
    if pi[2] = '+' then
      pi[2] := [];
    fi;
    if IsList(pi[2]) and Length(pi[2]) mod 2 = 0 then
      w := [];
      i := 1;
      # signed parts in reversed order
      for l in Reversed(pi[2]) do
        # the first sign is empty
        if i = 1 then
          Append(w, [2..i+l-1]);
        else
          Append(w, [i, i-1..3]);
          Append(w, [1..i+l-1]);
        fi;
        i := i + l;
      od;
      # the unsigned cycles
      for l in pi[1] do
        r := l mod 2;
        Append(w, i + Concatenation([1,3..l-1-r], [2,4..l+r-2]));
        i := i + l;
      od;
      # cosmetics for lexicographics
      if w <> [] and w[1] = 2 then
        w[1] := 1;
      fi;
      # classes are labelled with '+', if they have representatives in
      # the parabolic subgroup of type A_{l-1}, given by {1,3,4,..}
      if pi[2] = [] and ForAll(pi[1], x-> x mod 2 = 0) then
        Add(res, w);
        w := ShallowCopy(w);
        w[1] := 2;
      fi;
      Add(res, w);
    fi;
  od;
  return res;
end);

CHEVIE.AddData("ClassInfo", "D", function(n)
  local res;
  res := CHEVIE.GetData("ClassInfo", "imp", 2, 2, n);
  res.classparams := List(res.classparams, function(x)
    if Length(x) = 2 then
      return x;
    elif x[3] = 0 then
      return [x[1], '+'];
    else
      return [x[1], '-'];
    fi;
  end);
  res.classtext := CHEVIE.GetData("WordsClassRepresentatives", "D", n, 
                                  res.classparams);
  Unbind(res.centralizers);
  return res;
end);

CHEVIE.AddData("WordsClassRepresentatives", "I", function(m)
  local r, x, i;
  if m mod 2 = 0 then
    r := [[], [1], [2]];
  else
    r := [[], [1]];
  fi;
  x := [1, 2];
  for i in [1..QuoInt(m, 2)] do
    Add(r, ShallowCopy(x));
    Append(x, [1, 2]);
  od;
  return r;
end);

CHEVIE.AddData("ClassInfo", "I", function(m)
  local r, clnp, g1, g2, gen, perm, i, m1, cl;
  r := CHEVIE.GetData("WordsClassRepresentatives", "I", m);
  clnp := List(r, IntListToString);
  g1 := ();
  i := 2;
  while 2*i <= m+1 do
    g1 := g1*(i, m-i+2);
    i := i+1;
  od;
  g2 := ();
  i := 1;
  while 2*i <= m do
    g2 := g2*(i, m-i+1);
    i := i+1;
  od;
  gen := [g1, g2];
  perm := function(l)
    if Length(l) = 0 then
      return ();
    else
      return Product(gen{l});
    fi;
  end;
  m1 := QuoInt(m, 2);
  if m mod 2 = 0 then
    cl := [1, m1, m1];
    Append(cl, 0*[1..m1-1] + 2);
    Add(cl, 1);
  else
    cl := [1, m];
    Append(cl, 0*[1..m1] + 2);
  fi;
  return rec(classtext := r, classnames := clnp, classparams := clnp,
             orders := List(r, i-> Order(perm(i))), classes := cl);
end);

# names of classes of G(p,q,r)
CHEVIE.AddData("ClassName", "imp", function(p)
  local p1;
  if IsList(p) and ForAll(p, IsList) then
    if Sum(p, Sum) = 1 then
      return CHEVIE_FormatRootOfUnity(E(Length(p))^(Position(p, [1])-1), true);
    else
      return PartitionTupleToString(p : TeX := false);
    fi;
  elif IsList(p) and ForAll(p, IsInt) then
    return IntListToString(p);
  elif IsList(p) and ForAll(p{[1..Length(p)-1]}, IsList) and
       IsInt(p[Length(p)]) then
    p1 := p{[1..Length(p)-1]};
    Append(p1, [Length(p1), p[Length(p)]]);
    return PartitionTupleToString(p1 : TeX := false);
  else
    Error("ClassName: unexpected parameter");
  fi;
end);

CHEVIE.AddData("ClassInfo", "imp", function(p, q, r)
  local times, res, i, j, a, trans, I, S, sort, d;
  times := function(e, o)
    return Concatenation(List([1..e], x-> o));
  end;
  if [q, r] = [2, 2] then
    res := rec(classtext := [], classparams := [], classnames := []);
    for i in [0..p-1] do
      for j in [0..QuoInt(p-i-1, 2)] do
        Add(res.classparams, Concatenation(0*[1..j]+1, 0*[1..i]));
        Add(res.classtext, Concatenation(0*[1..j]+1, times(i, [1,2,3])));
        Add(res.classnames, Concatenation("", times(j, "1"), times(i, "z")));
      od;
    od;
    for j in [2, 3] do
      for i in [0..QuoInt(p, 2)-1] do
        Add(res.classparams, Concatenation([j], 0*[1..i]));
        Add(res.classtext, Concatenation([j], times(i, [1,2,3])));
        Add(res.classnames, Concatenation(String(j), times(i, "z")));
      od;
    od;
    res.orders := List(res.classparams, function(c)
      if Length(c) > 0 and c[1] in [2, 3] then
        return Lcm(2, QuoInt(p, Gcd(Number(c, x-> x = 0), p)));
      else
        return Lcm(QuoInt(p, Gcd(Number(c, x-> x = 0), p)),
                   QuoInt(QuoInt(p, 2), Gcd(Number(c, x-> x = 1),
                                            QuoInt(p, 2))));
      fi;
    end);
    res.classes := List(res.classparams, function(c)
      if Length(c) > 0 and c[1] in [2, 3] then
        return QuoInt(p, q);
      elif 1 in c then
        return 2;
      else
        return 1;
      fi;
    end);
    res.centralizers := List(res.classes, x-> 2*p/x);
    return res;
  elif q = 1 then
    res := rec(classparams := PartitionTuples(r, p));
    res.classtext := List(res.classparams, function(S)
      local l, w, d, keys;
      S := Concatenation(List([1..p], i-> List(S[i], t-> [t, i-1])));
      keys := List(S, a-> [a[1], -a[2]]);
      SortParallel(keys, S);
      l := 0;
      w := [];
      for d in S do
        # non-reduced word because this is the one used by Halverson-Ram
        # for characters of the Hecke algebra
        Append(w, times(d[2], Concatenation([l+1, l..2], [1..l+1])));
        Append(w, [l+2..l+d[1]]);
        l := l + d[1];
      od;
      return w;
    end);
    res.classnames := List(res.classparams,
                           CHEVIE.RawData("ClassName", "imp"));
    res.orders := List(res.classparams, m-> Lcm(List([1..Length(m)],
      function(i)
        if Length(m[i]) = 0 then
          return 1;
        else
          return Lcm(m[i]*p/Gcd(i-1, p));
        fi;
      end)));
    res.centralizers := List(res.classparams, m-> p^Sum(m, Length) *
         Product(List(m, pp-> Product(Collected(pp),
                                      y-> Factorial(y[2])*y[1]^y[2]))));
    res.classes := List(res.centralizers, x-> QuoInt(p^r*Factorial(r), x));
    return res;
  else
    # According to Hughes, "On decompositions in complex imprimitive
    # reflection groups", Indagationes 88 (1985) 207--219:
    #
    # Let l=(S_0,..,S_{p-1}) be a p-partition of r specifying a class C
    # of G(p,1,r) as above; C is in G(p,q,r) iff q divides
    # sum_i i*|S_i|; C splits in d classes for the largest d|q which
    # divides all parts of all S_i and such that |S_i|=0 if d does not
    # divide i; if w is in C and t is the first generator of G(p,1,r)
    # then t^i w t^-i for i in [0..d-1] are representatives of classes
    # of G(p,q,r) which meet C.
    trans := function(w)
      local d, res, word, add, l, i;
      # translate words in G(p,1,r) into words of G(p,q,r); use that if
      # t,s2 (resp. s1,s2) are the first 2 generators of G(p,1,r) (resp.
      # G(p,p,r)) then s1=s2^t thus s2^(t^i)= (s1s2)^i s2 [the first 3
      # generators of G(p,q,r) are t^q,s1,s2].
      d := 0;
      res := [];
      word := function(l, i)
        return List(i + [l, l-1..1], j-> 1 + (j mod 2));
      end;
      # here we try to reduce words
      add := function(a)
        local l;
        l := Length(res);
        if l > 0 and res[l] = a then
          res := res{[1..l-1]};
        elif p = q and a in [1, 2] and l >= q and
             res{[l-q+1..l]} = word(q, 3-a) then
          res := Concatenation(res{[1..l-q]}, word(q-1, 3-a));
        else
          Add(res, a);
        fi;
      end;
      for l in w do
        if l = 1 then
          d := d+1;
        elif l <> 2 then
          add(l);
        else
          d := d mod p;
          if d = 0 then
            add(2);
          else
            for i in [1..p-d-1] do
              add(1);
              add(2);
            od;
            add(1);
          fi;
        fi;
      od;
      d := d mod p;
      if d mod q <> 0 then
        Error("ClassInfo imp: unexpected word");
      elif d <> 0 then
        res := Concatenation(1+res, 0*[1..QuoInt(d, q)]+1);
      elif p <> q then
        res := 1 + res;
      fi;
      return res;
    end;
    I := CHEVIE.GetData("ClassInfo", "imp", p, 1, r);
    res := rec(classtext := [], classparams := [], classnames := [],
               orders := [], centralizers := []);
    for i in Filtered([1..Length(I.classparams)], i->
               List(I.classparams[i], Length)*[0..p-1] mod q = 0) do
      S := I.classparams[i];
      a := Concatenation(S);
      Add(a, q);
      Append(a, Filtered([1..p], j-> Length(S[j]) <> 0) - 1);
      # number of pieces the class splits
      a := Gcd(a);
      for j in [0..a-1] do
        Add(res.classtext,
            trans(Concatenation(0*[1..j]+1, I.classtext[i], 0*[1..p-j]+1)));
        if a > 1 then
          Add(res.classparams, Concatenation(S, [p*j/a]));
        else
          Add(res.classparams, S);
        fi;
        Add(res.orders, I.orders[i]);
        Add(res.centralizers, I.centralizers[i]*a/q);
      od;
    od;
    res.classes := List(res.centralizers, x-> res.centralizers[1]/x);
    res.classnames := List(res.classparams,
                           CHEVIE.RawData("ClassName", "imp"));
    return res;
  fi;
end);

############################################################################
##  twisted types (Coxeter cosets): the classtext are words w such that
##  w*phi is a representative of a phi-class (phi the reduced twisting 
##  element)

CHEVIE.AddData("WordsClassRepresentatives", "2A", function(n, part...)
  local redw, guesslongest, l, w0, p;
  if Length(part) > 0 then 
    part := part[1];
  else 
    part := Partitions(n+1);
  fi;
  # make word from permutation
  redw := function(n, w) 
    local l, i; 
    l := [];
    while true do
      i := PositionProperty([1..n], j-> j^w > (j+1)^w);
      if i = fail then 
        return l;
      fi;
      Add(l, i); 
      w := (i, i+1) * w;
    od;
  end;
  # returns longest element in class p, see Geck/Kim
  guesslongest := function(p) 
    local x, off, i;
    p := Concatenation(Filtered(p, i-> i mod 2 = 0),
                       Filtered(p, i-> i <> 1 and i mod 2 = 1));
    x := (); 
    off := 0;
    for i in p do
      x := x * Product(List([2..i], j-> (l[off+1], l[off+j])), ());
      off := off + i;
    od;
    return x;
  end;
  l := []; 
  w0 := ();
  for p in [1..QuoInt(n+1, 2)] do 
    Append(l, [p, n-p+2]); 
    w0 := w0 * (p, n-p+2); 
  od;
  if n mod 2 = 0 then 
    Add(l, QuoInt(n, 2) + 1); 
  fi;
  return List(part, p-> redw(n, guesslongest(p) * w0));
end);

CHEVIE.AddData("ClassInfo", "2A", function(n)
  local res;
  res := CHEVIE.GetData("ClassInfo", "A", n);
  res.classtext := CHEVIE.GetData("WordsClassRepresentatives", "2A", n, 
                                  res.classparams);
  Unbind(res.orders);
  return res;
end);

CHEVIE.AddData("ClassInfo", "2D", function(n)
  local B, l;
  B := CHEVIE.GetData("ClassInfo", "B", n);
  l := Filtered([1..Length(B.classtext)], 
                i-> Length(B.classparams[i][2]) mod 2 = 1);
  return rec(classnames := B.classnames{l},
             classparams := B.classparams{l},
             classes := B.classes{l},
             classtext := List(B.classtext{l}, function(l)
    local res, i, n;
    # 1 is the automorphism, and u=121 is the new generator of W(2D). We 
    # deal with words with an odd number of 1. To gather one 1 at right we
    # go left to right doing substitutions 11->, 12->u1, and 1a->a1 if 
    # a<>2.
    res := [];
    n := 1;
    for i in [1..Length(l)] do
      if l[i] = 1 then 
        n := (n+1) mod 2;
      elif l[i] = 2 then 
        Add(res, 2-n);
      else 
        Add(res, l[i]);
      fi;
    od;
    return res;
  end));
end);

CHEVIE.AddData("ClassInfo", "2I", function(m)
  local res, x, i;
  res := rec(classtext := [[]]); 
  x := [1];
  for i in [1..QuoInt(m+1, 2)] do 
    Add(res.classtext, ShallowCopy(x)); 
    Append(x, [2, 1]); 
  od;
  res.classnames := List(res.classtext, IntListToString);
  res.classparams := res.classnames;
  res.classes := [m];
  Append(res.classes, 0*[1..QuoInt(m, 2)] + 2);
  if m mod 2 = 1 then 
    Add(res.classes, 1);
  fi;
  return res;
end);
