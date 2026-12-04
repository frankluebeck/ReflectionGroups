############################################################################
##
#W  RootsBourbaki.g      GAP package ReflectionGroups          Frank Lübeck
##
##  Simple roots of the irreducible Weyl groups as in the "Planches" of
##  N. Bourbaki, Groupes et algèbres de Lie, Chap. IV-VI. The roots are
##  given with respect to the standard basis e_1, e_2, ... of the euclidean
##  space used there (for types A_l, E_6, E_7 and G_2 the roots span a
##  proper subspace of this space). The ordering of the roots is the
##  ordering in Bourbaki, for types B, C, D and G this is the reverse
##  ordering of that used in this package.
##

# A_l in R^(l+1): e_i - e_(i+1)
CHEVIE.AddData("RootsBourbaki", "A", function(l)
  local res, v, i;
  res := [];
  for i in [1..l] do
    v := 0 * [1..l+1];
    v[i] := 1;
    v[i+1] := -1;
    Add(res, v);
  od;
  return res;
end);

# B_l in R^l: e_i - e_(i+1), e_l
CHEVIE.AddData("RootsBourbaki", "B", function(l)
  local res;
  res := CHEVIE.GetData("RootsBourbaki", "A", l-1);
  res := List(res, v-> v{[1..l]});
  Add(res, IdentityMat(l)[l]);
  return res;
end);

# C_l in R^l: e_i - e_(i+1), 2 e_l
CHEVIE.AddData("RootsBourbaki", "C", function(l)
  local res;
  res := CHEVIE.GetData("RootsBourbaki", "A", l-1);
  res := List(res, v-> v{[1..l]});
  Add(res, 2 * IdentityMat(l)[l]);
  return res;
end);

# D_l in R^l: e_i - e_(i+1), e_(l-1) + e_l
CHEVIE.AddData("RootsBourbaki", "D", function(l)
  local res, v;
  res := CHEVIE.GetData("RootsBourbaki", "A", l-1);
  res := List(res, v-> v{[1..l]});
  v := 0 * [1..l];
  v[l-1] := 1;
  v[l] := 1;
  Add(res, v);
  return res;
end);

# E_8 in R^8, E_6 and E_7 are spanned by the first 6 and 7 of these roots
CHEVIE.AddData("RootsBourbaki", "E", 8,
  [ [ 1/2, -1/2, -1/2, -1/2, -1/2, -1/2, -1/2, 1/2 ],
    [ 1, 1, 0, 0, 0, 0, 0, 0 ],
    [ -1, 1, 0, 0, 0, 0, 0, 0 ],
    [ 0, -1, 1, 0, 0, 0, 0, 0 ],
    [ 0, 0, -1, 1, 0, 0, 0, 0 ],
    [ 0, 0, 0, -1, 1, 0, 0, 0 ],
    [ 0, 0, 0, 0, -1, 1, 0, 0 ],
    [ 0, 0, 0, 0, 0, -1, 1, 0 ] ]);

CHEVIE.AddData("RootsBourbaki", "E", 7, function()
  return CHEVIE.GetData("RootsBourbaki", "E", 8){[1..7]};
end);

CHEVIE.AddData("RootsBourbaki", "E", 6, function()
  return CHEVIE.GetData("RootsBourbaki", "E", 8){[1..6]};
end);

# F_4 in R^4
CHEVIE.AddData("RootsBourbaki", "F", 4,
  [ [ 0, 1, -1, 0 ], [ 0, 0, 1, -1 ], [ 0, 0, 0, 1 ],
    [ 1/2, -1/2, -1/2, -1/2 ] ]);

# G_2 in R^3 (in the plane x_1 + x_2 + x_3 = 0)
CHEVIE.AddData("RootsBourbaki", "G", 2,
  [ [ 1, -1, 0 ], [ -2, 1, 1 ] ]);
