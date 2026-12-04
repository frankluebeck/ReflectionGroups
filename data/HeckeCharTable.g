############################################################################
##  
#W  HeckeCharTable.g      GAP package ReflectionGroups          Frank Lübeck
##  
##  Character tables of the Iwahori-Hecke algebras of the irreducible finite
##  Coxeter groups: the values chi(T_w) of the irreducible characters on 
##  the basis elements T_w for w the class representatives given by the 
##  ClassInfo data (rows and columns ordered as in the CharTable data).
##  
##  The functions get the rank (or bond) if this is not part of the key, 
##  then a list q of parameters for the generators (T_s satisfies 
##  (T_s - q_s)(T_s + 1) = 0) and a list r of square roots of these 
##  parameters (entries may be unbound if the roots are not needed).
##  
##  For types A and B the Murnaghan-Nakayama type formulae of the generic 
##  character tables by Götz Pfeiffer are used, type D is obtained from 
##  types A and B. The tables for the exceptional types were exported from
##  the CHEVIE data in GAP 3 (by Meinolf Geck, Jean Michel and others).
##  

# matrix of the generic table of type A_{n-1} (Pfeiffer), rows and columns
# for the partitions of n in the ordering of Partitions(n)
CHEVIE.AddData("HkMatrix", "A", function(n, q)
  local pm, scheme, hooks, charCol, i, beta, m, k, t, res;
  pm := []; 
  scheme := [];
  # how to encode all hooks
  hooks := function(beta, m)
    local prs, i, j, leg, cbs, hks, hk, pr, ll, lg, lh, new, gamma, c;
    prs := [];
    # find all hooks
    for i in beta do 
      leg := 0;
      for j in [i-1, i-2..0] do
        if j in beta then 
          leg := leg + 1;
        else 
          Add(prs, [rec(from := i, to := j, leg := leg)]);
        fi;
      od;
    od;
    # construct combinations
    cbs := ShallowCopy(prs); 
    hks := List([1..m], x-> []);
    c := 1;
    while c <= Length(cbs) do 
      hk := cbs[c];
      c := c + 1;
      # extend
      for pr in prs do
        if pr[1].to > hk[Length(hk)].from then 
          Add(cbs, Concatenation(hk, pr));
        fi;
      od;
      # encode
      ll := Sum(hk, x-> x.from - x.to);
      lg := Sum(hk, x-> x.leg);
      lh := Length(hk);
      new := rec(wgt := (-1)^lg * q^(ll-lg-lh) * (q-1)^(lh-1), adr := 1);
      # recalculate address
      if ll < m-1 then
        gamma := Difference(beta, List(hk, x-> x.from));
        UniteSet(gamma, List(hk, x-> x.to));
        if 0 in gamma then
          j := 0; 
          while j < Length(gamma) and gamma[j+1] = j do 
            j := j+1;
          od;
          gamma := gamma{[j+1..Length(gamma)]} - j;
        fi;
        new.adr := Position(pm[m-ll], gamma);
      fi;
      Add(hks[ll], new);
    od;
    return hks;
  end;
  # collect hook encodings
  for i in [1..n] do
    pm[i] := List(Partitions(i), BetaSet);
    scheme[i] := [];
    for beta in pm[i] do 
      Add(scheme[i], hooks(beta, i));
    od;
  od;
  # how to construct a new column
  charCol := function(n, t, k) 
    local col, pi, hk, val;
    col := [];
    for pi in scheme[n] do 
      val := 0*q;
      for hk in pi[k] do 
        val := val + hk.wgt * t[hk.adr];
      od;
      Add(col, val);
    od;
    return col;
  end;
  pm := List([1..n-1], x-> []);
  # construct the columns
  for m in [1..QuoInt(n, 2)] do
    Add(pm[m], charCol(m, [1], m));
    for k in [m+1..n-m] do
      for t in pm[k-m] do 
        Add(pm[k], charCol(k, t, m));
      od;
    od;
  od;
  res := [];
  for k in [1..n-1] do
    for t in pm[n-k] do 
      Add(res, charCol(n, t, k));
    od;
  od;
  Add(res, charCol(n, [1], n));
  return TransposedMat(res);
end);

# matrix of the generic table of type B_n with parameters Q (first 
# generator) and q (others) (Pfeiffer), rows and columns for the double 
# partitions of n in the ordering of PartitionTuples(n, 2)
CHEVIE.AddData("HkMatrix", "B", function(n, y, x)
  local DoublePartitions, pm, scheme, hooks, charCol, i, beta, m, k, t, 
        res, p1, p2;
  DoublePartitions := function(n) 
    local m, k, pm, t, s, res;
    if n = 0 then 
      return [[[], []]];
    fi;
    pm := List([1..n], x-> []);
    # second position
    for m in [1..n] do
      Add(pm[m], [[], [m]]);
      for k in [m+1..n] do
        for t in pm[k-m] do
          s := [[], [m]];
          Append(s[2], t[2]);
          Add(pm[k], s);
        od;
      od;
    od;
    # first position
    for m in [1..QuoInt(n, 2)] do
      Add(pm[m], [[m], []]);
      for k in [m+1..n-m] do
        for t in pm[k-m] do
          s := [[m], t[2]];
          Append(s[1], t[1]);
          Add(pm[k], s);
        od;
      od;
    od;
    # collect
    res := [];
    for k in [1..n-1] do
      for t in pm[n-k] do
        s := [[k], t[2]];
        Append(s[1], t[1]);
        Add(res, s);
      od;
    od;
    Add(res, [[n], []]);
    Append(res, pm[n]);
    return res;
  end;
  pm := []; 
  scheme := [];
  # how to encode all hooks
  hooks := function(beta, m)
    local i, j, k, hk, pr, cbs, prs, leg, hks, lb, ll, lg, lh, gamma, new, c;
    hks := List([1..m], x-> []);
    prs := [];
    lb := [Length(beta[1]), Length(beta[2])];
    # find all hooks
    for i in [1, 2] do
      prs[i] := [];
      for j in beta[i] do 
        leg := 0;
        for k in Reversed([0..j-1]) do
          if k in beta[i] then 
            leg := leg + 1;
          else 
            Add(prs[i], rec(from := j, to := k, leg := leg, 
                            pow := m + k - lb[i]));
          fi;
        od;
      od;
    od;
    # construct combinations
    cbs := List(prs[1], x-> [[x], []]);
    Append(cbs, List(prs[2], x-> [[], [x]]));
    c := 1;
    while c <= Length(cbs) do
      hk := cbs[c];
      c := c + 1;
      # extend
      for pr in prs[1] do
        if hk[2] = [] and pr.to > hk[1][Length(hk[1])].from then
          new := List(hk, ShallowCopy);
          Add(new[1], pr);
          Add(cbs, new);
        fi;
      od;
      for pr in prs[2] do
        if hk[2] = [] or pr.to > hk[2][Length(hk[2])].from then
          new := List(hk, ShallowCopy);
          Add(new[2], pr);
          Add(cbs, new);
        fi;
      od;
      # encode
      ll := Sum(hk[1], x-> x.from - x.to) + Sum(hk[2], x-> x.from - x.to);
      lg := Sum(hk[1], x-> x.leg) + Sum(hk[2], x-> x.leg);
      lh := Length(hk[1]) + Length(hk[2]);
      new := rec(wgt := [(-1)^lg * x^(ll-lg-lh) * (x-1)^(lh-1), 0*x], 
                 adr := 1);
      if lh = 1 then
        if IsBound(hk[1][1]) then 
          new.wgt[2] := (-1)^lg * y * x^hk[1][1].pow;
        else
          new.wgt[2] := (-1)^(lg+1) * x^hk[2][1].pow;
        fi;
      fi;
      # recalculate address
      if ll < m then
        gamma := [];
        for i in [1, 2] do
          gamma[i] := Difference(beta[i], List(hk[i], x-> x.from));
          UniteSet(gamma[i], List(hk[i], x-> x.to));
          if 0 in gamma[i] then
            j := 0;
            while j < Length(gamma[i]) and gamma[i][j+1] = j do 
              j := j+1;
            od;
            gamma[i] := gamma[i]{[j+1..Length(gamma[i])]} - j;
          fi;
        od;
        new.adr := Position(pm[m-ll], gamma);
      fi;
      Add(hks[ll], new);
    od;
    return hks;
  end;
  # collect hook encodings
  for i in [1..n] do
    pm[i] := List(PartitionTuples(i, 2), p-> List(p, BetaSet));
    scheme[i] := [];
    for beta in pm[i] do
      Add(scheme[i], hooks(beta, i));
    od;
  od;
  # how to construct a new column
  charCol := function(n, t, k, p) 
    local col, pi, hk, val; 
    col := [];
    for pi in scheme[n] do
      val := 0*y;
      for hk in pi[k] do 
        val := val + hk.wgt[p] * t[hk.adr];
      od;
      Add(col, val);
    od;
    return col;
  end;
  # construct the columns
  pm := List([1..n], x-> []);
  # second position
  for m in [1..n] do
    Add(pm[m], charCol(m, [1], m, 2));
    for k in [m+1..n] do
      for t in pm[k-m] do
        Add(pm[k], charCol(k, t, m, 2));
      od;
    od;
  od;
  # first position
  for m in [1..QuoInt(n, 2)] do
    Add(pm[m], charCol(m, [1], m, 1));
    for k in [m+1..n-m] do
      for t in pm[k-m] do
        Add(pm[k], charCol(k, t, m, 1));
      od;
    od;
  od;
  # collect
  res := [];
  for k in [1..n-1] do
    for t in pm[n-k] do 
      Add(res, charCol(n, t, k, 1));
    od;
  od;
  Add(res, charCol(n, [1], n, 1));
  Append(res, pm[n]);
  p1 := DoublePartitions(n);
  p2 := PartitionTuples(n, 2);
  res := Permuted(res, Sortex(p1)/Sortex(p2));
  return TransposedMat(res);
end);

CHEVIE.AddData("HeckeCharTable", "A", function(n, q, r)
  return CHEVIE.GetData("HkMatrix", "A", n+1, q[1]);
end);

CHEVIE.AddData("HeckeCharTable", "B", function(n, q, r)
  local Q;
  if n = 1 then
    Q := q[1];
    return [[1, -1], [1, Q]];
  fi;
  return CHEVIE.GetData("HkMatrix", "B", n, q[1], q[2]);
end);

# type D from types A and B (as in CHEVIE)
CHEVIE.AddData("HeckeCharTable", "D", function(n, q, r)
  local u, B, pB, A, pA, ci, ch, BHk, AHk, res, alpha, pi, row, delta, vb, 
        va, val;
  u := q[1];
  B := CHEVIE.GetData("HkMatrix", "B", n, 1, u);
  pB := PartitionTuples(n, 2);
  if n mod 2 = 0 then
    A := CHEVIE.GetData("HkMatrix", "A", n/2, u^2);
    pA := Partitions(n/2);
  fi;
  BHk := function(a, p)
    return B[Position(pB, a)][Position(pB, p)];
  end;
  AHk := function(a, p)
    return A[Position(pA, a)][Position(pA, p)];
  end;
  ci := CHEVIE.GetData("ClassInfo", "D", n).classparams;
  ch := CHEVIE.GetData("CharInfo", "D", n).charparams;
  res := [];
  for alpha in ch do
    row := [];
    for pi in ci do
      if not IsList(alpha[2]) then
        delta := [alpha[1], alpha[1]];
        if not IsList(pi[2]) then
          vb := BHk(delta, [pi[1], []])/2;
          va := (u+1)^Length(pi[1])/2 * AHk(alpha[1], pi[1]/2);
          if "+-"[alpha[3]+1] = pi[2] then 
            val := vb + va;
          else 
            val := vb - va;
          fi;
        else 
          val := BHk(delta, pi)/2;
        fi;
      else
        if not IsList(pi[2]) then 
          val := BHk(alpha, [pi[1], []]);
        else 
          val := BHk(alpha, pi);
        fi;
      fi;
      Add(row, val);
    od;
    Add(res, row);
  od;
  return res;
end);

# dihedral groups I_2(m)
CHEVIE.AddData("HeckeCharTable", "I", function(m, q, r)
  local u, v, squv, ct, cl;
  u := q[1];
  v := q[2];
  if m mod 2 <> 0 or u = v then 
    squv := u;
  else
    if not (IsBound(r[1]) and IsBound(r[2])) then
      Error("need square roots of the parameters");
    fi;
    squv := r[1]*r[2];
  fi;
  ct := [[u, v]];
  if m mod 2 = 0 then 
    Append(ct, [[u, -u^0], [-v^0, v]]);
  fi;
  Add(ct, [-v^0, -v^0]);
  cl := CHEVIE.GetData("ClassInfo", "I", m).classtext;
  ct := List(ct, i-> List(cl, x-> Product(i{x}, u^0)));
  Append(ct, List([1..QuoInt(m-1, 2)], j-> List(cl, function(w)
    local k;
    if w = [] then 
      return 2*v^0;
    elif w = [1] then 
      return u-1;
    elif w = [2] then 
      return v-1;
    else 
      k := QuoInt(Length(w), 2);
      return squv^k * (E(m)^(k*j) + E(m)^(-k*j));
    fi;
  end)));
  return ct;
end);

# the exceptional types (exported from CHEVIE in GAP 3)
CHEVIE.AddData("HeckeCharTable", "E", 6, function(q, r)
  local u, v, x, y;
  u := q[1];
  return [
[1, u^12, u^2, u^24, u^2, u^4, u^6, u^4, u^4, u^12, u^4, u^14, u^4, u^8, u^6, \
u, u^3, u^13, u^3, u^3, u^5, u^5, u^5, u^5, u^7],
[1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, -1, -1, -1, -1, -1, -1, -1, -1, \
-1, -1],
[10, -6*u^6, 3-4*u+3*u^2, u^12, 1-4*u+u^2, 1+2*u^2+u^4, 2*u^3, -u-u^3, 0, -3*u\
^6, 0, -u^6+2*u^7-u^8, 1-u+2*u^2-u^3+u^4, u^4, -u^3, -5+5*u, -2+3*u-3*u^2+2*u^\
3, 3*u^6-3*u^7, u-u^2, -1+2*u-2*u^2+u^3, -1-u^2+u^3+u^5, 0, 0, 0, 0],
[6, -4*u^9+2*u^12, -2*u+4*u^2, -3*u^20, -u+4*u^2, -2*u^3+2*u^4, 2*u^6, -2*u^3+\
2*u^4, -u^3+2*u^4, u^10, -u^3+2*u^4, -2*u^11, -3*u^3+2*u^4, 0, -u^5, -1+5*u, -\
3*u^2+3*u^3, -3*u^10+u^13, -u^2+3*u^3, -2*u^2+3*u^3, -3*u^4+u^5, -u^4+u^5, -u^\
4+u^5, -2*u^4+u^5, u^7],
[6, 2-4*u^3, 4-2*u, -3*u^4, 4-u, 2-2*u, 2, 2-2*u, 2-u, u^2, 2-u, -2*u^3, 2-3*u\
, 0, -u, -5+u, -3+3*u, -1+3*u^3, -3+u, -3+2*u, -1+3*u, -1+u, -1+u, -1+2*u, -1],
[20, -4*u^3+12*u^6-4*u^9, 4-12*u+4*u^2, -7*u^12, 4-6*u+4*u^2, -2*u+6*u^2-2*u^3\
, 4*u^3, -2*u+4*u^2-2*u^3, -u+2*u^2-u^3, u^6, -u-u^3, -2*u^7, -3*u+8*u^2-3*u^3\
, -u^4, u^3, -10+10*u, -1+9*u-9*u^2+u^3, -u^4-3*u^6+3*u^7+u^9, -1+3*u-3*u^2+u^\
3, -1+6*u-6*u^2+u^3, -5*u^2+5*u^3, -u^2+u^3, 0, -2*u^2+2*u^3, -u^3+u^4],
[15, 6*u^6-8*u^9+u^12, 1-8*u+6*u^2, 6*u^16, 1-4*u+6*u^2, 3*u^2-4*u^3+u^4, 2*u^\
3+u^6, 2*u^2-4*u^3+u^4, u^2-2*u^3+u^4, 2*u^8, -2*u^3+u^4, u^8+u^10, 4*u^2-6*u^\
3+u^4, 0, 0, -5+10*u, 3*u-9*u^2+3*u^3, 3*u^7+u^9-3*u^10, u-3*u^2+3*u^3, 2*u-6*\
u^2+3*u^3, 5*u^3-3*u^4, u^3-u^4, -u^4, 2*u^3-2*u^4, u^4],
[15, 1-8*u^3+6*u^6, 6-8*u+u^2, 6*u^8, 6-4*u+u^2, 1-4*u+3*u^2, 1+2*u^3, 1-4*u+2\
*u^2, 1-2*u+u^2, 2*u^4, 1-2*u, u^4+u^6, 1-6*u+4*u^2, 0, 0, -10+5*u, -3+9*u-3*u\
^2, 3*u^3-u^4-3*u^6, -3+3*u-u^2, -3+6*u-2*u^2, 3*u-5*u^2, u-u^2, u, 2*u-2*u^2,\
 -u^3],
[15, 2*u^6+9*u^8-4*u^9, 2-6*u+7*u^2, -3*u^16, -5*u+5*u^2, 2*u^2-2*u^3+3*u^4, 2\
*u^3-3*u^4, u^2-2*u^3+2*u^4, -u^3+u^4, u^8, -u^2-u^3, u^10, -u+2*u^2-4*u^3+3*u\
^4, 0, -u^4, -5+10*u, -1+3*u-6*u^2+5*u^3, 4*u^9-u^10, -3*u^2+2*u^3, 2*u-4*u^2+\
4*u^3, -u^2+u^3-3*u^4+2*u^5, u^5, -u^3, -u^4+u^5, u^4-u^5],
[15, -4*u^3+9*u^4+2*u^6, 7-6*u+2*u^2, -3*u^8, 5-5*u, 3-2*u+2*u^2, -3*u^2+2*u^3\
, 2-2*u+u^2, 1-u, u^4, -u-u^2, u^4, 3-4*u+2*u^2-u^3, 0, -u^2, -10+5*u, -5+6*u-\
3*u^2+u^3, u^3-4*u^4, -2+3*u, -4+4*u-2*u^2, -2+3*u-u^2+u^3, -1, u^2, -1+u, u^2\
-u^3],
[20, 9*u^8-8*u^9+3*u^12, 1-8*u+11*u^2, 2*u^18, -5*u+10*u^2, u^2-6*u^3+4*u^4, -\
3*u^4+3*u^6, u^2-5*u^3+4*u^4, -3*u^3+3*u^4, -2*u^9, -2*u^3+3*u^4, 2*u^10-u^11,\
 3*u^2-7*u^3+5*u^4, -u^6, 0, -5+15*u, 3*u-9*u^2+8*u^3, 5*u^9-4*u^10+u^13, -4*u\
^2+6*u^3, u-7*u^2+7*u^3, 3*u^3-5*u^4+3*u^5, -2*u^4+u^5, -u^4+u^5, u^3-3*u^4+2*\
u^5, -2*u^5+u^7],
[20, 3-8*u^3+9*u^4, 11-8*u+u^2, 2*u^6, 10-5*u, 4-6*u+u^2, 3-3*u^2, 4-5*u+u^2, \
3-3*u, -2*u^3, 3-2*u, -u^3+2*u^4, 5-7*u+3*u^2, -u^2, 0, -15+5*u, -8+9*u-3*u^2,\
 -1+4*u^3-5*u^4, -6+4*u, -7+7*u-u^2, -3+5*u-3*u^2, -1+2*u, -1+u, -2+3*u-u^2, -\
1+2*u^2],
[24, -2*u^6+9*u^8+u^12, 4-12*u+8*u^2, 6*u^14, 2-8*u+6*u^2, 1+5*u^2-4*u^3+u^4, \
2*u^3-3*u^4+u^6, -u+3*u^2-3*u^3+u^4, u^2-2*u^3, 2*u^7, u^2+u^4, -2*u^8+u^9, -3\
*u+6*u^2-5*u^3+2*u^4, 0, 0, -10+14*u, -1+9*u-9*u^2+5*u^3, -2*u^7+2*u^9, 2*u-4*\
u^2+2*u^3, -1+4*u-8*u^2+3*u^3, u-3*u^2+4*u^3-2*u^4+u^5, u^3, 0, -u^2+u^3-u^4, \
u^4-u^5],
[24, 1+9*u^4-2*u^6, 8-12*u+4*u^2, 6*u^10, 6-8*u+2*u^2, 1-4*u+5*u^2+u^4, 1-3*u^\
2+2*u^3, 1-3*u+3*u^2-u^3, -2*u+u^2, 2*u^5, 1+u^2, u^5-2*u^6, 2-5*u+6*u^2-3*u^3\
, 0, 0, -14+10*u, -5+9*u-9*u^2+u^3, -2*u^4+2*u^6, -2+4*u-2*u^2, -3+8*u-4*u^2+u\
^3, -1+2*u-4*u^2+3*u^3-u^4, -u^2, 0, u-u^2+u^3, u^2-u^3],
[30, -8*u^6+9*u^8-12*u^9+u^12, 3-14*u+13*u^2, 3*u^16, 1-9*u+11*u^2, 5*u^2-6*u^\
3+4*u^4, -3*u^4+u^6, 3*u^2-6*u^3+3*u^4, u^2-3*u^3+2*u^4, -u^8, u^2-3*u^3+u^4, \
-u^8, -u+6*u^2-10*u^3+4*u^4, 0, u^4, -10+20*u, -1+6*u-15*u^2+8*u^3, -3*u^7+3*u\
^9-4*u^10, u-6*u^2+5*u^3, 4*u-10*u^2+7*u^3, -u^2+6*u^3-6*u^4+2*u^5, u^3-u^4+u^\
5, u^3-u^4, 2*u^3-3*u^4+u^5, -u^5],
[30, 1-12*u^3+9*u^4-8*u^6, 13-14*u+3*u^2, 3*u^8, 11-9*u+u^2, 4-6*u+5*u^2, 1-3*\
u^2, 3-6*u+3*u^2, 2-3*u+u^2, -u^4, 1-3*u+u^2, -u^6, 4-10*u+6*u^2-u^3, 0, u^2, \
-20+10*u, -8+15*u-6*u^2+u^3, 4*u^3-3*u^4+3*u^6, -5+6*u-u^2, -7+10*u-4*u^2, -2+\
6*u-6*u^2+u^3, -1+u-u^2, u-u^2, -1+3*u-2*u^2, u^2],
[60, 9*u^4-6*u^6+9*u^8, 16-28*u+16*u^2, -3*u^12, 8-22*u+8*u^2, 2-6*u+8*u^2-6*u\
^3+2*u^4, -3*u^2+10*u^3-3*u^4, 1-4*u+6*u^2-4*u^3+u^4, -u+2*u^2-u^3, -3*u^6, 0,\
 -u^6+2*u^7-u^8, 3-10*u+12*u^2-10*u^3+3*u^4, 0, u^3, -30+30*u, -9+21*u-21*u^2+\
9*u^3, -u^4+5*u^6-5*u^7+u^9, -1+7*u-7*u^2+u^3, -5+14*u-14*u^2+5*u^3, -1+5*u-6*\
u^2+6*u^3-5*u^4+u^5, 0, u^2-u^3, u-u^2+u^3-u^4, -2*u^3+2*u^4],
[80, -4*u^3+9*u^4-26*u^6+9*u^8-4*u^9, 20-40*u+20*u^2, -10*u^12, 12-28*u+12*u^2\
, 2-8*u+14*u^2-8*u^3+2*u^4, -3*u^2+6*u^3-3*u^4, 1-6*u+10*u^2-6*u^3+u^4, -2*u+4\
*u^2-2*u^3, 2*u^6, -u+4*u^2-u^3, u^6+u^8, 3-13*u+20*u^2-13*u^3+3*u^4, -u^4, 0,\
 -40+40*u, -10+30*u-30*u^2+10*u^3, 8*u^6-8*u^7, -2+10*u-10*u^2+2*u^3, -6+20*u-\
20*u^2+6*u^3, -1+5*u-11*u^2+11*u^3-5*u^4+u^5, -u^2+u^3, -u^2+u^3, u-3*u^2+3*u^\
3-u^4, -u^3+u^4],
[90, -8*u^3+9*u^4-8*u^6+9*u^8-8*u^9, 21-48*u+21*u^2, 9*u^12, 15-30*u+15*u^2, 1\
-10*u+18*u^2-10*u^3+u^4, -3*u^2+8*u^3-3*u^4, 1-7*u+14*u^2-7*u^3+u^4, -3*u+6*u^\
2-3*u^3, -3*u^6, -2*u+4*u^2-2*u^3, -u^6+2*u^7-u^8, 2-15*u+26*u^2-15*u^3+2*u^4,\
 0, -u^3, -45+45*u, -9+36*u-36*u^2+9*u^3, -u^4+2*u^6-2*u^7+u^9, -3+12*u-12*u^2\
+3*u^3, -6+24*u-24*u^2+6*u^3, 5*u-15*u^2+15*u^3-5*u^4, -2*u^2+2*u^3, -u^2+u^3,\
 u-5*u^2+5*u^3-u^4, -2*u^3+2*u^4],
[60, -14*u^6+18*u^8-8*u^9, 11-28*u+21*u^2, 6*u^14, 4-21*u+14*u^2, -4*u+7*u^2-1\
0*u^3+4*u^4, 6*u^3-6*u^4, -2*u+6*u^2-7*u^3+3*u^4, 2*u^2-3*u^3+u^4, 2*u^7, u^2-\
2*u^3, u^7-2*u^8, 1-6*u+13*u^2-13*u^3+6*u^4, 0, 0, -25+35*u, -5+18*u-24*u^2+13\
*u^3, 3*u^6-8*u^7+4*u^9-u^10, 4*u-10*u^2+4*u^3, -2+11*u-17*u^2+9*u^3, 2*u-5*u^\
2+8*u^3-7*u^4+3*u^5, -u^4, 0, -u^2+2*u^3-2*u^4+u^5, 2*u^4-u^5],
[60, -8*u^3+18*u^4-14*u^6, 21-28*u+11*u^2, 6*u^10, 14-21*u+4*u^2, 4-10*u+7*u^2\
-4*u^3, -6*u^2+6*u^3, 3-7*u+6*u^2-2*u^3, 1-3*u+2*u^2, 2*u^5, -2*u+u^2, -2*u^6+\
u^7, 6-13*u+13*u^2-6*u^3+u^4, 0, 0, -35+25*u, -13+24*u-18*u^2+5*u^3, u^3-4*u^4\
+8*u^6-3*u^7, -4+10*u-4*u^2, -9+17*u-11*u^2+2*u^3, -3+7*u-8*u^2+5*u^3-2*u^4, u\
, 0, -1+2*u-2*u^2+u^3, u^2-2*u^3],
[64, -4*u^6+18*u^8-16*u^9+2*u^12, 8-32*u+24*u^2, -8*u^15, 4-20*u+20*u^2, -2*u+\
10*u^2-14*u^3+4*u^4, 4*u^3-6*u^4+2*u^6, -u+8*u^2-11*u^3+4*u^4, 3*u^2-6*u^3+2*u\
^4, 0, 2*u^2-4*u^3+2*u^4, 0, -4*u+16*u^2-18*u^3+6*u^4, u^5, 0, -24+40*u, -2+18\
*u-30*u^2+14*u^3, -2*u^7+6*u^9-4*u^10, 4*u-12*u^2+8*u^3, -1+10*u-22*u^2+11*u^3\
, -6*u^2+12*u^3-10*u^4+2*u^5, 2*u^3-2*u^4, u^3-u^4, -u^2+5*u^3-4*u^4+u^5, 2*u^\
4-2*u^5],
[64, 2-16*u^3+18*u^4-4*u^6, 24-32*u+8*u^2, -8*u^9, 20-20*u+4*u^2, 4-14*u+10*u^\
2-2*u^3, 2-6*u^2+4*u^3, 4-11*u+8*u^2-u^3, 2-6*u+3*u^2, 0, 2-4*u+2*u^2, 0, 6-18\
*u+16*u^2-4*u^3, u^3, 0, -40+24*u, -14+30*u-18*u^2+2*u^3, 4*u^3-6*u^4+2*u^6, -\
8+12*u-4*u^2, -11+22*u-10*u^2+u^3, -2+10*u-12*u^2+6*u^3, 2*u-2*u^2, u-u^2, -1+\
4*u-5*u^2+u^3, 2*u^2-2*u^3],
[81, 9*u^4-6*u^6+18*u^8-12*u^9, 15-42*u+24*u^2, 0, 9-27*u+18*u^2, -6*u+15*u^2-\
12*u^3+3*u^4, -3*u^2+6*u^3-6*u^4, -4*u+11*u^2-10*u^3+2*u^4, -u+5*u^2-4*u^3+u^4\
, 0, 3*u^2-3*u^3, 0, 1-9*u+22*u^2-18*u^3+4*u^4, 0, 0, -36+45*u, -6+27*u-36*u^2\
+12*u^3, u^5+2*u^6-2*u^7-u^8+4*u^9-u^10, -1+8*u-13*u^2+5*u^3, -3+18*u-24*u^2+9\
*u^3, 2*u-10*u^2+15*u^3-8*u^4+u^5, -u^2+2*u^3-u^4, u^3, -3*u^2+5*u^3-3*u^4, -u\
^3+2*u^4-u^5],
[81, -12*u^3+18*u^4-6*u^6+9*u^8, 24-42*u+15*u^2, 0, 18-27*u+9*u^2, 3-12*u+15*u\
^2-6*u^3, -6*u^2+6*u^3-3*u^4, 2-10*u+11*u^2-4*u^3, 1-4*u+5*u^2-u^3, 0, -3*u+3*\
u^2, 0, 4-18*u+22*u^2-9*u^3+u^4, 0, 0, -45+36*u, -12+36*u-27*u^2+6*u^3, u^3-4*\
u^4+u^5+2*u^6-2*u^7-u^8, -5+13*u-8*u^2+u^3, -9+24*u-18*u^2+3*u^3, -1+8*u-15*u^\
2+10*u^3-2*u^4, u-2*u^2+u^3, -u^2, 3*u-5*u^2+3*u^3, u^2-2*u^3+u^4]];
end);

CHEVIE.AddData("HeckeCharTable", "F", 4, function(q, r)
  local u, v, x, y;
  u := q[1];
  v := q[3];
  return [
[1, u^12*v^12, u^2*v^2, u^2, u^4*v^6, u^6*v^6, v^2, u^6*v^4, u^8*v^8, u^4*v^4,\
 u^2*v^2, u, u^3*v^6, u*v^2, u*v^2, u^3*v^2, v, u^6*v^3, u^2*v, u^2*v, u^2*v^3\
, u*v, u*v, u^7*v^7, u^3*v^3],
[1, u^12, u^2, u^2, u^4, u^6, 1, u^6, u^8, u^4, u^2, u, u^3, u, u, u^3, -1, -u\
^6, -u^2, -u^2, -u^2, -u, -u, -u^7, -u^3],
[1, v^12, v^2, 1, v^6, v^6, v^2, v^4, v^8, v^4, v^2, -1, -v^6, -v^2, -v^2, -v^\
2, v, v^3, v, v, v^3, -v, -v, -v^7, -v^3],
[1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, 1, 1\
, 1, 1],
[2, 2*u^12*v^6, u^2+u^2*v^2, 2*u^2, 2*u^4*v^3, 2*u^6*v^3, -v, -u^6*v^2, -u^8*v\
^4, -u^4*v^2, -u^2*v, 2*u, 2*u^3*v^3, -u*v, -u*v, u^3+u^3*v^2, -1+v, -u^6+u^6*\
v^3, -u^2+u^2*v, -u^2+u^2*v, 0, -u+u*v, -u+u*v, -u^7*v^3+u^7*v^4, 0],
[2, 2*v^6, 1+v^2, 2, 2*v^3, 2*v^3, -v, -v^2, -v^4, -v^2, -v, -2, -2*v^3, v, v,\
 -1-v^2, -1+v, -1+v^3, -1+v, -1+v, 0, 1-v, 1-v, v^3-v^4, 0],
[2, 2*u^6*v^12, v^2+u^2*v^2, -u, -u^2*v^6, 2*u^3*v^6, 2*v^2, 2*u^3*v^4, -u^4*v\
^8, -u^2*v^4, -u*v^2, -1+u, u^3*v^6-v^6, u*v^2-v^2, u*v^2-v^2, 0, 2*v, 2*u^3*v\
^3, -u*v, -u*v, u^2*v^3+v^3, -v+u*v, -v+u*v, -u^3*v^7+u^4*v^7, 0],
[2, 2*u^6, 1+u^2, -u, -u^2, 2*u^3, 2, 2*u^3, -u^4, -u^2, -u, -1+u, -1+u^3, -1+\
u, -1+u, 0, -2, -2*u^3, u, u, -1-u^2, 1-u, 1-u, u^3-u^4, 0],
[4, 4*u^6*v^6, 1+u^2+v^2+u^2*v^2, -2*u, -2*u^2*v^3, 4*u^3*v^3, -2*v, -2*u^3*v^\
2, u^4*v^4, u^2*v^2, u*v, -2+2*u, -2*v^3+2*u^3*v^3, v-u*v, v-u*v, 0, -2+2*v, -\
2*u^3+2*u^3*v^3, u-u*v, u-u*v, 0, 1-u-v+u*v, 1-u-v+u*v, u^3*v^3-u^3*v^4-u^4*v^\
3+u^4*v^4, 0],
[9, 9*u^8*v^8, -4*u*v+u^2+v^2+3*u^2*v^2, -3*u+3*u^2, 0, -3*u^4*v^4, -3*v+3*v^2\
, 0, 0, 0, 0, -3+6*u, 3*u*v^4-3*u^2*v^4+2*u^3*v^3+u^3*v^6, v-2*u*v+2*u*v^2-v^2\
, -u*v+u*v^2, -2*u^2*v+u^3*v^2, -3+6*v, 2*u^3*v^3+3*u^4*v-3*u^4*v^2+u^6*v^3, u\
-2*u*v-u^2+2*u^2*v, -u*v+u^2*v, -2*u*v^2+u^2*v^3, 1-2*u-2*v+4*u*v, -u-v+3*u*v,\
 u^4*v^5+u^5*v^4-u^5*v^5, -u^2*v^2],
[9, 9*u^8*v^4, 1-4*u*v+3*u^2+u^2*v^2, -3*u+3*u^2, 0, -3*u^4*v^2, 3-3*v, 0, 0, \
0, 0, -3+6*u, 3*u*v^2-3*u^2*v^2+u^3+2*u^3*v^3, -1+2*u+v-2*u*v, u-u*v, -2*u^2*v\
+u^3, -6+3*v, -2*u^3+3*u^4*v-3*u^4*v^2-u^6, 2*u-u*v-2*u^2+u^2*v, u-u^2, 2*u*v-\
u^2, 2-4*u-v+2*u*v, 1-3*u+u*v, -u^4*v^2+u^5*v^2-u^5*v^3, u^2*v],
[9, 9*u^4*v^8, 1-4*u*v+3*v^2+u^2*v^2, 3-3*u, 0, -3*u^2*v^4, -3*v+3*v^2, 0, 0, \
0, 0, -6+3*u, 3*u*v^4-3*u^2*v^4-2*v^3-v^6, 2*v-u*v+u*v^2-2*v^2, v-v^2, 2*u*v-v\
^2, -3+6*v, 3*u^2*v-3*u^2*v^2+v^3+2*u^3*v^3, -1+u+2*v-2*u*v, v-u*v, -2*u*v^2+v\
^3, 2-u-4*v+2*u*v, 1-3*v+u*v, -u^2*v^4+u^2*v^5-u^3*v^5, u*v^2],
[9, 9*u^4*v^4, 3-4*u*v+u^2+v^2, 3-3*u, 0, -3*u^2*v^2, 3-3*v, 0, 0, 0, 0, -6+3*\
u, -1+3*u*v^2-3*u^2*v^2-2*v^3, -2+u+2*v-u*v, -1+v, -1+2*u*v, -6+3*v, -1+3*u^2*\
v-3*u^2*v^2-2*u^3, -2+2*u+v-u*v, -1+u, -1+2*u*v, 4-2*u-2*v+u*v, 3-u-v, -u^2*v^\
2+u^2*v^3+u^3*v^2, -u*v],
[6, 6*u^6*v^6, -4*u*v+u^2+v^2, 1-2*u+u^2, u^2*v^2-2*u^2*v^3+u^2*v^4, 2*u^3*v^3\
, 1-2*v+v^2, u^2*v^2-2*u^3*v^2+u^4*v^2, 3*u^4*v^4, 3*u^2*v^2, -u*v, -3+3*u, 3*\
u*v^4-3*u^2*v^2, -1+v-u*v+u*v^2, 0, u*v-u^2*v, -3+3*v, -3*u^2*v^2+3*u^4*v, -1+\
u-u*v+u^2*v, 0, u*v-u*v^2, 2-u-v+2*u*v, -u-v, -u^3*v^4-u^4*v^3, 0],
[6, 6*u^6*v^6, 1-4*u*v+u^2*v^2, 1-2*u+u^2, u^2*v^2-2*u^2*v^3+u^2*v^4, 2*u^3*v^\
3, 1-2*v+v^2, u^2*v^2-2*u^3*v^2+u^4*v^2, 3*u^4*v^4, 3*u^2*v^2, -u*v, -3+3*u, 3\
*u*v^2-3*u^2*v^4, u+v-u*v-v^2, 0, u*v-u^2*v, -3+3*v, 3*u^2*v-3*u^4*v^2, u+v-u*\
v-u^2, 0, u*v-u*v^2, 1-2*u-2*v+u*v, 1+u*v, u^3*v^3+u^4*v^4, 0],
[12, 12*u^6*v^6, 1-8*u*v+u^2+v^2+u^2*v^2, 2-4*u+2*u^2, -u^2*v^2+2*u^2*v^3-u^2*\
v^4, 4*u^3*v^3, 2-4*v+2*v^2, -u^2*v^2+2*u^3*v^2-u^4*v^2, -3*u^4*v^4, -3*u^2*v^\
2, u*v, -6+6*u, 3*u*v^2+3*u*v^4-3*u^2*v^2-3*u^2*v^4, -1+u+2*v-2*u*v+u*v^2-v^2,\
 0, 2*u*v-2*u^2*v, -6+6*v, 3*u^2*v-3*u^2*v^2+3*u^4*v-3*u^4*v^2, -1+2*u+v-2*u*v\
-u^2+u^2*v, 0, 2*u*v-2*u*v^2, 3-3*u-3*v+3*u*v, 1-u-v+u*v, u^3*v^3-u^3*v^4-u^4*\
v^3+u^4*v^4, 0],
[4, -4*u^9*v^9, -2*u*v+2*u^2*v^2, -u+2*u^2, -2*u^3*v^4+u^3*v^5, 0, -v+2*v^2, -\
2*u^4*v^3+u^5*v^3, -2*u^6*v^6, 2*u^3*v^3, 0, -1+3*u, -3*u^2*v^4+u^3*v^6, -u*v+\
u*v^2-v^2, u*v^2, -u^2*v+u^3*v^2, -1+3*v, -3*u^4*v^2+u^6*v^3, -u*v-u^2+u^2*v, \
u^2*v, -u*v^2+u^2*v^3, -u-v+2*u*v, 2*u*v, -2*u^5*v^5, 0],
[4, -4*u^9*v^3, -2*u*v+2*u^2, -u+2*u^2, u^3*v-2*u^3*v^2, 0, 2-v, -2*u^4*v+u^5*\
v, -2*u^6*v^2, 2*u^3*v, 0, -1+3*u, -3*u^2*v^2+u^3, -1+u-u*v, u, -u^2*v+u^3, -3\
+v, 3*u^4*v-u^6, u-u^2+u^2*v, -u^2, u*v-u^2, 1-2*u+u*v, -2*u, 2*u^5*v^2, 0],
[4, -4*u^3*v^9, -2*u*v+2*v^2, 2-u, -2*u*v^4+u*v^5, 0, -v+2*v^2, u*v^3-2*u^2*v^\
3, -2*u^2*v^6, 2*u*v^3, 0, -3+u, 3*u*v^4-v^6, v+u*v^2-v^2, -v^2, u*v-v^2, -1+3\
*v, -3*u^2*v^2+v^3, -1+v-u*v, v, -u*v^2+v^3, 1-2*v+u*v, -2*v, 2*u^2*v^5, 0],
[4, -4*u^3*v^3, 2-2*u*v, 2-u, u*v-2*u*v^2, 0, 2-v, u*v-2*u^2*v, -2*u^2*v^2, 2*\
u*v, 0, -3+u, -1+3*u*v^2, -1+u+v, -1, -1+u*v, -3+v, -1+3*u^2*v, -1+u+v, -1, -1\
+u*v, 2-u-v, 2, -2*u^2*v^2, 0],
[8, -8*u^9*v^6, -4*u*v+2*u^2+2*u^2*v^2, -2*u+4*u^2, -u^3*v^2-u^3*v^4, 0, 1-3*v\
+v^2, 2*u^4*v^2-u^5*v^2, 2*u^6*v^4, -2*u^3*v^2, 0, -2+6*u, -3*u^2*v^2-3*u^2*v^\
4+2*u^3*v^3, u+v-2*u*v+u*v^2, -u*v, -2*u^2*v+u^3+u^3*v^2, -4+4*v, 3*u^4*v-3*u^\
4*v^2-u^6+u^6*v^3, u-u*v-2*u^2+2*u^2*v, -u^2+u^2*v, u*v-u*v^2, 1-3*u-v+3*u*v, \
-2*u+2*u*v, 0, 0],
[8, -8*u^3*v^6, 2-4*u*v+2*v^2, 4-2*u, -u*v^2-u*v^4, 0, 1-3*v+v^2, -u*v^2+2*u^2\
*v^2, 2*u^2*v^4, -2*u*v^2, 0, -6+2*u, 3*u*v^2+3*u*v^4-2*v^3, -1+2*v-u*v-v^2, v\
, -1+2*u*v-v^2, -4+4*v, -1+3*u^2*v-3*u^2*v^2+v^3, -2+u+2*v-u*v, -1+v, u*v-u*v^\
2, 3-u-3*v+u*v, 2-2*v, 0, 0],
[8, -8*u^6*v^9, -4*u*v+2*v^2+2*u^2*v^2, 1-3*u+u^2, 2*u^2*v^4-u^2*v^5, 0, -2*v+\
4*v^2, -u^2*v^3-u^4*v^3, 2*u^4*v^6, -2*u^2*v^3, 0, -4+4*u, 3*u*v^4-3*u^2*v^4+u\
^3*v^6-v^6, v-u*v+2*u*v^2-2*v^2, u*v^2-v^2, u*v-u^2*v, -2+6*v, -3*u^2*v^2+2*u^\
3*v^3-3*u^4*v^2, u+v-2*u*v+u^2*v, -u*v, -2*u*v^2+u^2*v^3+v^3, 1-u-3*v+3*u*v, -\
2*v+2*u*v, 0, 0],
[8, -8*u^6*v^3, 2-4*u*v+2*u^2, 1-3*u+u^2, -u^2*v+2*u^2*v^2, 0, 4-2*v, -u^2*v-u\
^4*v, 2*u^4*v^2, -2*u^2*v, 0, -4+4*u, -1+3*u*v^2-3*u^2*v^2+u^3, -2+2*u+v-u*v, \
-1+u, u*v-u^2*v, -6+2*v, 3*u^2*v-2*u^3+3*u^4*v, -1+2*u-u*v-u^2, u, -1+2*u*v-u^\
2, 3-3*u-v+u*v, 2-2*u, 0, 0],
[16, -16*u^6*v^6, 2-8*u*v+2*u^2+2*v^2+2*u^2*v^2, 2-6*u+2*u^2, u^2*v^2+u^2*v^4,\
 0, 2-6*v+2*v^2, u^2*v^2+u^4*v^2, -2*u^4*v^4, 2*u^2*v^2, 0, -8+8*u, 3*u*v^2+3*\
u*v^4-3*u^2*v^2-3*u^2*v^4-2*v^3+2*u^3*v^3, -1+u+3*v-3*u*v+u*v^2-v^2, v-u*v, 2*\
u*v-2*u^2*v, -8+8*v, 3*u^2*v-3*u^2*v^2-2*u^3+2*u^3*v^3+3*u^4*v-3*u^4*v^2, -1+3\
*u+v-3*u*v-u^2+u^2*v, u-u*v, 2*u*v-2*u*v^2, 4-4*u-4*v+4*u*v, 2-2*u-2*v+2*u*v, \
0, 0]];
end);

# The 2-dimensional characters need a square root s of q1*q2, chosen as in
# CHEVIE if q1 = q2 or one is the cube of the other, otherwise s = r1*r2.
# (With this choice the specialization q1 = q2 = 1 gives the character 
# table of W; note that CHEVIE in GAP 3 uses -r1*r2 for s.)
CHEVIE.AddData("HeckeCharTable", "G", 2, function(q, r)
  local q1, q2, s;
  q1 := q[1];
  q2 := q[2];
  if q1 = q2 then
    s := q1;
  elif q1 = q2^3 then
    s := q2^2;
  elif q2 = q1^3 then
    s := q1^2;
  elif IsBound(r[1]) and IsBound(r[2]) then
    s := r[1]*r[2];
  else
    Error("need square roots of the parameters");
  fi;
  return [
    [1, q2, q1, q1*q2, q1^2*q2^2, q1^3*q2^3],
    [1, -1, -1, 1, 1, 1],
    [1, q2, -1, -q2, q2^2, -q2^3],
    [1, -1, q1, -q1, q1^2, -q1^3],
    [2, q2-1, q1-1, s, -q1*q2, -2*s^3],
    [2, q2-1, q1-1, -s, -q1*q2, 2*s^3]] * One(q1);
end);

CHEVIE.AddData("HeckeCharTable", "H", 3, function(q, r)
  local u, v, x, y;
  if not IsBound(r[1]) then
    Error("need square roots of the parameters");
  fi;
  x := r[1];
  return [
[1, -1, 1, 1, 1, -1, 1, -1, -1, -1],
[1, x^2, x^4, x^4, x^4, x^6, x^8, x^10, x^18, x^30],
[5, -3+2*x^2, 1-x^2, 2-2*x^2+x^4, 1-2*x^2, 0, 1-x^4, x^4, 0, -5*x^12],
[5, -2+3*x^2, -x^2+x^4, 1-2*x^2+2*x^4, -2*x^2+x^4, 0, -x^4+x^8, -x^6, 0, 5*x^1\
8],
[3, -2+x^2, 1+(-1+ER(5))/2*x^2, 1-2*x^2, 1-x^2, (1-ER(5))/2*x^2, 1+(-1-ER(5))/\
2*x^4, 0, (1+ER(5))/2*x^6, 3*x^10],
[3, -2+x^2, 1+(-1-ER(5))/2*x^2, 1-2*x^2, 1-x^2, (1+ER(5))/2*x^2, 1+(-1+ER(5))/\
2*x^4, 0, (1-ER(5))/2*x^6, 3*x^10],
[3, -1+2*x^2, (-1+ER(5))/2*x^2+x^4, -2*x^2+x^4, -x^2+x^4, (-1+ER(5))/2*x^4, (-\
1-ER(5))/2*x^4+x^8, 0, (-1-ER(5))/2*x^12, -3*x^20],
[3, -1+2*x^2, (-1-ER(5))/2*x^2+x^4, -2*x^2+x^4, -x^2+x^4, (-1-ER(5))/2*x^4, (-\
1+ER(5))/2*x^4+x^8, 0, (-1+ER(5))/2*x^12, -3*x^20],
[4, -2+2*x^2, -x^2, 1-2*x^2+x^4, 1-x^2+x^4, x^3, -x^4, -x^5, x^9, -4*x^15],
[4, -2+2*x^2, -x^2, 1-2*x^2+x^4, 1-x^2+x^4, -x^3, -x^4, x^5, -x^9, 4*x^15]];
end);

