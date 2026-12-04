############################################################################
##  
#W  CartanMatrix.g        GAP package ReflectionGroups          Frank Lübeck
##  
##  Cartan matrices of the irreducible finite Coxeter groups. 
##  (Translated from the CHEVIE data files for GAP 3 by Meinolf Geck, 
##  Frank Lübeck, Jean Michel and others.)
##  
##  The entry [i][j] is the i-th simple coroot evaluated at the j-th simple
##  root. Optional further arguments give the ratio 'type' of the lengths 
##  of two classes of roots (types B, F, G, I_2(m) for even m).
##  

CHEVIE.AddData("CartanMatrix", "A", function(n)
  local a, i;
  a := IdentityMat(n);
  for i in [1..n] do
    a[i][i] := 2;
    if i < n then 
      a[i][i+1] := -1; 
    fi;
    if i > 1 then 
      a[i][i-1] := -1; 
    fi;
  od;
  return a;
end);

# type = 2 for B, type = 1 for C, type = ER(2) for the symmetric matrix
CHEVIE.AddData("CartanMatrix", "B", function(n, opt...)
  local type, a;
  if Length(opt) > 0 then 
    type := opt[1];
  else 
    type := 2;
  fi;
  a := CHEVIE.GetData("CartanMatrix", "A", n);
  if n >= 2 then 
    a[1][2] := -type;
    a[2][1] := 2/a[1][2];
  fi;
  return a;
end);

CHEVIE.AddData("CartanMatrix", "D", function(n)
  local a, m;
  m := Maximum(n, 3);
  a := CHEVIE.GetData("CartanMatrix", "A", m);
  a{[1..3]}{[1..3]} := [[2,0,-1],[0,2,-1],[-1,-1,2]];
  return a{[1..n]}{[1..n]};
end);

CHEVIE.AddData("CartanMatrix", "E", 6, 
  [ [ 2, 0, -1, 0, 0, 0 ], [ 0, 2, 0, -1, 0, 0 ], [ -1, 0, 2, -1, 0, 0 ],
    [ 0, -1, -1, 2, -1, 0 ], [ 0, 0, 0, -1, 2, -1 ], [ 0, 0, 0, 0, -1, 2 ] ]);

CHEVIE.AddData("CartanMatrix", "E", 7,
  [ [ 2, 0, -1, 0, 0, 0, 0 ], [ 0, 2, 0, -1, 0, 0, 0 ],
    [ -1, 0, 2, -1, 0, 0, 0 ], [ 0, -1, -1, 2, -1, 0, 0 ],
    [ 0, 0, 0, -1, 2, -1, 0 ], [ 0, 0, 0, 0, -1, 2, -1 ],
    [ 0, 0, 0, 0, 0, -1, 2 ] ]);

CHEVIE.AddData("CartanMatrix", "E", 8,
  [ [ 2, 0, -1, 0, 0, 0, 0, 0 ], [ 0, 2, 0, -1, 0, 0, 0, 0 ],
    [ -1, 0, 2, -1, 0, 0, 0, 0 ], [ 0, -1, -1, 2, -1, 0, 0, 0 ],
    [ 0, 0, 0, -1, 2, -1, 0, 0 ], [ 0, 0, 0, 0, -1, 2, -1, 0 ],
    [ 0, 0, 0, 0, 0, -1, 2, -1 ], [ 0, 0, 0, 0, 0, 0, -1, 2 ] ]);

# type = 1 for F4, type = ER(2) for the symmetric matrix
CHEVIE.AddData("CartanMatrix", "F", 4, function(opt...)
  local type;
  if Length(opt) > 0 then 
    type := opt[1];
  else 
    type := 1;
  fi;
  return [ [ 2, -1, 0, 0 ], [ -1, 2, -type, 0 ], [ 0, -2/type, 2, -1 ],
           [ 0, 0, -1, 2 ] ];
end);

# type = 1 for G2, type = ER(3) for the symmetric matrix
CHEVIE.AddData("CartanMatrix", "G", 2, function(opt...)
  local type;
  if Length(opt) > 0 then 
    type := opt[1];
  else 
    type := 1;
  fi;
  return [ [ 2, -type ], [ -3/type, 2 ] ];
end);

CHEVIE.AddData("CartanMatrix", "H", 3, 
  [ [ 2, -(1+ER(5))/2, 0 ], [ -(1+ER(5))/2, 2, -1 ], [ 0, -1, 2 ] ]);

CHEVIE.AddData("CartanMatrix", "H", 4,
  [ [ 2, -(1+ER(5))/2, 0, 0 ], [ -(1+ER(5))/2, 2, -1, 0 ], 
    [ 0, -1, 2, -1 ], [ 0, 0, -1, 2 ] ]);

# dihedral groups I_2(bond), default type is 1 for even bond and the 
# symmetric matrix for odd bond
CHEVIE.AddData("CartanMatrix", "I", function(bond, opt...)
  local m, type;
  m := [ [ 2, 0 ], [ 0, 2 ] ];
  if bond = 2 then 
    return m;
  fi;
  if Length(opt) > 0 then 
    type := opt[1];
  elif bond mod 2 = 0 then 
    type := 1;
  else 
    type := E(2*bond) + E(2*bond)^-1;
  fi;
  m[1][2] := -type;
  m[2][1] := (2 + E(bond) + E(bond)^-1) / m[1][2];
  return m;
end);
