############################################################################
##  
#W  ReflectionCoDegrees.g GAP package ReflectionGroups          Frank Lübeck
##  
##  Codegrees of the irreducible complex reflection groups which are not
##  (The data for the exceptional groups G4,...,G34 were exported from the
##  CHEVIE data files for GAP 3 by Jean Michel and others.)
##  

##  Coxeter groups (for Coxeter groups these are the degrees minus 2).

CHEVIE.AddData("ReflectionCoDegrees", "ST", 4,
  [ 0, 2 ]);

CHEVIE.AddData("ReflectionCoDegrees", "ST", 5,
  [ 0, 6 ]);

CHEVIE.AddData("ReflectionCoDegrees", "ST", 6,
  [ 0, 8 ]);

CHEVIE.AddData("ReflectionCoDegrees", "ST", 7,
  [ 0, 12 ]);

CHEVIE.AddData("ReflectionCoDegrees", "ST", 8,
  [ 0, 4 ]);

CHEVIE.AddData("ReflectionCoDegrees", "ST", 9,
  [ 0, 16 ]);

CHEVIE.AddData("ReflectionCoDegrees", "ST", 10,
  [ 0, 12 ]);

CHEVIE.AddData("ReflectionCoDegrees", "ST", 11,
  [ 0, 24 ]);

CHEVIE.AddData("ReflectionCoDegrees", "ST", 12,
  [ 0, 10 ]);

CHEVIE.AddData("ReflectionCoDegrees", "ST", 13,
  [ 0, 16 ]);

CHEVIE.AddData("ReflectionCoDegrees", "ST", 14,
  [ 0, 18 ]);

CHEVIE.AddData("ReflectionCoDegrees", "ST", 15,
  [ 0, 24 ]);

CHEVIE.AddData("ReflectionCoDegrees", "ST", 16,
  [ 0, 10 ]);

CHEVIE.AddData("ReflectionCoDegrees", "ST", 17,
  [ 0, 40 ]);

CHEVIE.AddData("ReflectionCoDegrees", "ST", 18,
  [ 0, 30 ]);

CHEVIE.AddData("ReflectionCoDegrees", "ST", 19,
  [ 0, 60 ]);

CHEVIE.AddData("ReflectionCoDegrees", "ST", 20,
  [ 0, 18 ]);

CHEVIE.AddData("ReflectionCoDegrees", "ST", 21,
  [ 0, 48 ]);

CHEVIE.AddData("ReflectionCoDegrees", "ST", 22,
  [ 0, 28 ]);

CHEVIE.AddData("ReflectionCoDegrees", "ST", 24,
  [ 0, 8, 10 ]);

CHEVIE.AddData("ReflectionCoDegrees", "ST", 25,
  [ 0, 3, 6 ]);

CHEVIE.AddData("ReflectionCoDegrees", "ST", 26,
  [ 0, 6, 12 ]);

CHEVIE.AddData("ReflectionCoDegrees", "ST", 27,
  [ 0, 18, 24 ]);

CHEVIE.AddData("ReflectionCoDegrees", "ST", 29,
  [ 0, 8, 12, 16 ]);

CHEVIE.AddData("ReflectionCoDegrees", "ST", 31,
  [ 0, 12, 16, 28 ]);

CHEVIE.AddData("ReflectionCoDegrees", "ST", 32,
  [ 0, 6, 12, 18 ]);

CHEVIE.AddData("ReflectionCoDegrees", "ST", 33,
  [ 0, 6, 8, 12, 14 ]);

CHEVIE.AddData("ReflectionCoDegrees", "ST", 34,
  [ 0, 12, 18, 24, 30, 36 ]);

CHEVIE.AddData("ReflectionCoDegrees", "imp", function(p, q, r)
  local res;
  res := p*[0..r-1];
  if p = q and p >= 2 and r > 2 then 
    res[r] := res[r] - r;
  fi;
  return res;
end);
