############################################################################
##  
#W  ReflectionDegrees.g   GAP package ReflectionGroups          Frank Lübeck
##  
##  Degrees of the basic invariants of the irreducible finite reflection 
##  groups. (Translated from the CHEVIE data files for GAP 3.)
##  

CHEVIE.AddData("ReflectionDegrees", "A", n-> [2..n+1]);
CHEVIE.AddData("ReflectionDegrees", "B", n-> 2*[1..n]);
CHEVIE.AddData("ReflectionDegrees", "D", n-> Concatenation(2*[1..n-1], [n]));
CHEVIE.AddData("ReflectionDegrees", "E", 6, [ 2, 5, 6, 8, 9, 12 ]);
CHEVIE.AddData("ReflectionDegrees", "E", 7, [ 2, 6, 8, 10, 12, 14, 18 ]);
CHEVIE.AddData("ReflectionDegrees", "E", 8, [ 2, 8, 12, 14, 18, 20, 24, 30 ]);
CHEVIE.AddData("ReflectionDegrees", "F", 4, [ 2, 6, 8, 12 ]);
CHEVIE.AddData("ReflectionDegrees", "G", 2, [ 2, 6 ]);
CHEVIE.AddData("ReflectionDegrees", "H", 3, [ 2, 6, 10 ]);
CHEVIE.AddData("ReflectionDegrees", "H", 4, [ 2, 12, 20, 30 ]);
CHEVIE.AddData("ReflectionDegrees", "I", m-> [ 2, m ]);
CHEVIE.AddData("ReflectionDegrees", "ST", 4,
  [ 4, 6 ]);

CHEVIE.AddData("ReflectionDegrees", "ST", 5,
  [ 6, 12 ]);

CHEVIE.AddData("ReflectionDegrees", "ST", 6,
  [ 4, 12 ]);

CHEVIE.AddData("ReflectionDegrees", "ST", 7,
  [ 12, 12 ]);

CHEVIE.AddData("ReflectionDegrees", "ST", 8,
  [ 8, 12 ]);

CHEVIE.AddData("ReflectionDegrees", "ST", 9,
  [ 8, 24 ]);

CHEVIE.AddData("ReflectionDegrees", "ST", 10,
  [ 12, 24 ]);

CHEVIE.AddData("ReflectionDegrees", "ST", 11,
  [ 24, 24 ]);

CHEVIE.AddData("ReflectionDegrees", "ST", 12,
  [ 6, 8 ]);

CHEVIE.AddData("ReflectionDegrees", "ST", 13,
  [ 8, 12 ]);

CHEVIE.AddData("ReflectionDegrees", "ST", 14,
  [ 6, 24 ]);

CHEVIE.AddData("ReflectionDegrees", "ST", 15,
  [ 12, 24 ]);

CHEVIE.AddData("ReflectionDegrees", "ST", 16,
  [ 20, 30 ]);

CHEVIE.AddData("ReflectionDegrees", "ST", 17,
  [ 20, 60 ]);

CHEVIE.AddData("ReflectionDegrees", "ST", 18,
  [ 30, 60 ]);

CHEVIE.AddData("ReflectionDegrees", "ST", 19,
  [ 60, 60 ]);

CHEVIE.AddData("ReflectionDegrees", "ST", 20,
  [ 12, 30 ]);

CHEVIE.AddData("ReflectionDegrees", "ST", 21,
  [ 12, 60 ]);

CHEVIE.AddData("ReflectionDegrees", "ST", 22,
  [ 12, 20 ]);

CHEVIE.AddData("ReflectionDegrees", "ST", 24,
  [ 4, 6, 14 ]);

CHEVIE.AddData("ReflectionDegrees", "ST", 25,
  [ 6, 9, 12 ]);

CHEVIE.AddData("ReflectionDegrees", "ST", 26,
  [ 6, 12, 18 ]);

CHEVIE.AddData("ReflectionDegrees", "ST", 27,
  [ 6, 12, 30 ]);

CHEVIE.AddData("ReflectionDegrees", "ST", 29,
  [ 4, 8, 12, 20 ]);

CHEVIE.AddData("ReflectionDegrees", "ST", 31,
  [ 8, 12, 20, 24 ]);

CHEVIE.AddData("ReflectionDegrees", "ST", 32,
  [ 12, 18, 24, 30 ]);

CHEVIE.AddData("ReflectionDegrees", "ST", 33,
  [ 4, 6, 10, 12, 18 ]);

CHEVIE.AddData("ReflectionDegrees", "ST", 34,
  [ 6, 12, 18, 24, 30, 42 ]);

CHEVIE.AddData("ReflectionDegrees", "imp", function(p, q, r)
  return Concatenation(p*[1..r-1], [QuoInt(r*p, q)]);
end);
