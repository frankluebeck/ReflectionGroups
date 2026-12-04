############################################################################
##  
#W  EigenvaluesGeneratingReflections.g  GAP package ReflectionGroups  Frank Lübeck
##  
##  Eigenvalues of the generating reflections, given as rationals r/s
##  (The data for the exceptional groups G4,...,G34 were exported from the
##  CHEVIE data files for GAP 3 by Jean Michel and others.)
##  

##  standing for E(s)^r.

CHEVIE.AddData("EigenvaluesGeneratingReflections", "ST", 4,
  [ 1/3, 1/3 ]);

CHEVIE.AddData("EigenvaluesGeneratingReflections", "ST", 5,
  [ 1/3, 1/3 ]);

CHEVIE.AddData("EigenvaluesGeneratingReflections", "ST", 6,
  [ 1/2, 1/3 ]);

CHEVIE.AddData("EigenvaluesGeneratingReflections", "ST", 7,
  [ 1/2, 1/3, 1/3 ]);

CHEVIE.AddData("EigenvaluesGeneratingReflections", "ST", 8,
  [ 1/4, 1/4 ]);

CHEVIE.AddData("EigenvaluesGeneratingReflections", "ST", 9,
  [ 1/2, 1/4 ]);

CHEVIE.AddData("EigenvaluesGeneratingReflections", "ST", 10,
  [ 1/3, 1/4 ]);

CHEVIE.AddData("EigenvaluesGeneratingReflections", "ST", 11,
  [ 1/2, 1/3, 1/4 ]);

CHEVIE.AddData("EigenvaluesGeneratingReflections", "ST", 12,
  [ 1/2, 1/2, 1/2 ]);

CHEVIE.AddData("EigenvaluesGeneratingReflections", "ST", 13,
  [ 1/2, 1/2, 1/2 ]);

CHEVIE.AddData("EigenvaluesGeneratingReflections", "ST", 14,
  [ 1/2, 1/3 ]);

CHEVIE.AddData("EigenvaluesGeneratingReflections", "ST", 15,
  [ 1/2, 1/3, 1/2 ]);

CHEVIE.AddData("EigenvaluesGeneratingReflections", "ST", 16,
  [ 1/5, 1/5 ]);

CHEVIE.AddData("EigenvaluesGeneratingReflections", "ST", 17,
  [ 1/2, 1/5 ]);

CHEVIE.AddData("EigenvaluesGeneratingReflections", "ST", 18,
  [ 1/3, 1/5 ]);

CHEVIE.AddData("EigenvaluesGeneratingReflections", "ST", 19,
  [ 1/2, 1/3, 1/5 ]);

CHEVIE.AddData("EigenvaluesGeneratingReflections", "ST", 20,
  [ 1/3, 1/3 ]);

CHEVIE.AddData("EigenvaluesGeneratingReflections", "ST", 21,
  [ 1/2, 1/3 ]);

CHEVIE.AddData("EigenvaluesGeneratingReflections", "ST", 22,
  [ 1/2, 1/2, 1/2 ]);

CHEVIE.AddData("EigenvaluesGeneratingReflections", "ST", 24,
  [ 1/2, 1/2, 1/2 ]);

CHEVIE.AddData("EigenvaluesGeneratingReflections", "ST", 25,
  [ 1/3, 1/3, 1/3 ]);

CHEVIE.AddData("EigenvaluesGeneratingReflections", "ST", 26,
  [ 1/2, 1/3, 1/3 ]);

CHEVIE.AddData("EigenvaluesGeneratingReflections", "ST", 27,
  [ 1/2, 1/2, 1/2 ]);

CHEVIE.AddData("EigenvaluesGeneratingReflections", "ST", 29,
  [ 1/2, 1/2, 1/2, 1/2 ]);

CHEVIE.AddData("EigenvaluesGeneratingReflections", "ST", 31,
  [ 1/2, 1/2, 1/2, 1/2, 1/2 ]);

CHEVIE.AddData("EigenvaluesGeneratingReflections", "ST", 32,
  [ 1/3, 1/3, 1/3, 1/3 ]);

CHEVIE.AddData("EigenvaluesGeneratingReflections", "ST", 33,
  [ 1/2, 1/2, 1/2, 1/2, 1/2 ]);

CHEVIE.AddData("EigenvaluesGeneratingReflections", "ST", 34,
  [ 1/2, 1/2, 1/2, 1/2, 1/2, 1/2 ]);

CHEVIE.AddData("EigenvaluesGeneratingReflections", "imp", function(p, q, r)
  local res;
  res := 0*[1..r] + 1/2;
  if q = 1 then 
    res[1] := 1/p;
  elif q <> p then 
    res := Concatenation([q/p], res);
  fi;
  return res;
end);
