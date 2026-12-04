############################################################################
##  
#W  BraidRelations.g     GAP package ReflectionGroups          Frank Lübeck
##  
##  Braid relations for the generators of irreducible complex reflection
##  groups which are not Coxeter groups (for Coxeter groups they are
##  determined by the Coxeter matrix). Each relation is a pair of words
##  [w1, w2] meaning w1 = w2.
##  (The data for the exceptional groups were exported from the CHEVIE
##  data files for GAP 3 by Jean Michel and others.)
##  

CHEVIE.AddData("BraidRelations", "ST", 4,
  [ [ [ 1, 2, 1 ], [ 2, 1, 2 ] ] ]);

CHEVIE.AddData("BraidRelations", "ST", 5,
  [ [ [ 1, 2, 1, 2 ], [ 2, 1, 2, 1 ] ] ]);

CHEVIE.AddData("BraidRelations", "ST", 6,
  [ [ [ 1, 2, 1, 2, 1, 2 ], [ 2, 1, 2, 1, 2, 1 ] ] ]);

CHEVIE.AddData("BraidRelations", "ST", 7,
  [ [ [ 1, 2, 3 ], [ 2, 3, 1 ] ], [ [ 1, 2, 3 ], [ 3, 1, 2 ] ] ]);

CHEVIE.AddData("BraidRelations", "ST", 8,
  [ [ [ 1, 2, 1 ], [ 2, 1, 2 ] ] ]);

CHEVIE.AddData("BraidRelations", "ST", 9,
  [ [ [ 1, 2, 1, 2, 1, 2 ], [ 2, 1, 2, 1, 2, 1 ] ] ]);

CHEVIE.AddData("BraidRelations", "ST", 10,
  [ [ [ 1, 2, 1, 2 ], [ 2, 1, 2, 1 ] ] ]);

CHEVIE.AddData("BraidRelations", "ST", 11,
  [ [ [ 1, 2, 3 ], [ 2, 3, 1 ] ], [ [ 1, 2, 3 ], [ 3, 1, 2 ] ] ]);

CHEVIE.AddData("BraidRelations", "ST", 12,
  [ [ [ 1, 2, 3, 1 ], [ 2, 3, 1, 2 ] ], [ [ 1, 2, 3, 1 ], [ 3, 1, 2, 3 ] ] ]);

CHEVIE.AddData("BraidRelations", "ST", 13,
  [ [ [ 3, 1, 2, 3 ], [ 2, 3, 1, 2 ] ], 
  [ [ 1, 2, 3, 1, 2 ], [ 3, 1, 2, 3, 1 ] ] ]);

CHEVIE.AddData("BraidRelations", "ST", 14,
  [ [ [ 1, 2, 1, 2, 1, 2, 1, 2 ], [ 2, 1, 2, 1, 2, 1, 2, 1 ] ] ]);

CHEVIE.AddData("BraidRelations", "ST", 15,
  [ [ [ 3, 1, 2 ], [ 1, 2, 3 ] ], [ [ 2, 3, 1, 2, 1 ], [ 3, 1, 2, 1, 2 ] ] ]);

CHEVIE.AddData("BraidRelations", "ST", 16,
  [ [ [ 1, 2, 1 ], [ 2, 1, 2 ] ] ]);

CHEVIE.AddData("BraidRelations", "ST", 17,
  [ [ [ 1, 2, 1, 2, 1, 2 ], [ 2, 1, 2, 1, 2, 1 ] ] ]);

CHEVIE.AddData("BraidRelations", "ST", 18,
  [ [ [ 1, 2, 1, 2 ], [ 2, 1, 2, 1 ] ] ]);

CHEVIE.AddData("BraidRelations", "ST", 19,
  [ [ [ 1, 2, 3 ], [ 2, 3, 1 ] ], [ [ 1, 2, 3 ], [ 3, 1, 2 ] ] ]);

CHEVIE.AddData("BraidRelations", "ST", 20,
  [ [ [ 1, 2, 1, 2, 1 ], [ 2, 1, 2, 1, 2 ] ] ]);

CHEVIE.AddData("BraidRelations", "ST", 21,
  [ [ [ 1, 2, 1, 2, 1, 2, 1, 2, 1, 2 ], [ 2, 1, 2, 1, 2, 1, 2, 1, 2, 1 ] ] ]);

CHEVIE.AddData("BraidRelations", "ST", 22,
  [ [ [ 1, 2, 3, 1, 2 ], [ 2, 3, 1, 2, 3 ] ], 
  [ [ 1, 2, 3, 1, 2 ], [ 3, 1, 2, 3, 1 ] ] ]);

CHEVIE.AddData("BraidRelations", "ST", 24,
  [ [ [ 1, 2, 1 ], [ 2, 1, 2 ] ], [ [ 1, 3, 1 ], [ 3, 1, 3 ] ], 
  [ [ 3, 2, 3, 2 ], [ 2, 3, 2, 3 ] ], 
  [ [ 2, 3, 1, 2, 3, 1, 2, 3, 1 ], [ 3, 2, 3, 1, 2, 3, 1, 2, 3 ] ] ]);

CHEVIE.AddData("BraidRelations", "ST", 25,
  [ [ [ 1, 2, 1 ], [ 2, 1, 2 ] ], [ [ 1, 3 ], [ 3, 1 ] ], 
  [ [ 2, 3, 2 ], [ 3, 2, 3 ] ] ]);

CHEVIE.AddData("BraidRelations", "ST", 26,
  [ [ [ 1, 2, 1, 2 ], [ 2, 1, 2, 1 ] ], [ [ 1, 3 ], [ 3, 1 ] ], 
  [ [ 2, 3, 2 ], [ 3, 2, 3 ] ] ]);

CHEVIE.AddData("BraidRelations", "ST", 27,
  [ [ [ 2, 1, 2 ], [ 1, 2, 1 ] ], [ [ 3, 1, 3 ], [ 1, 3, 1 ] ], 
  [ [ 3, 2, 3, 2 ], [ 2, 3, 2, 3 ] ], 
  [ [ 3, 2, 3, 1, 2, 3, 1, 2, 3, 1, 2, 3 ], 
      [ 2, 3, 1, 2, 3, 1, 2, 3, 1, 2, 3, 2 ] ] ]);

CHEVIE.AddData("BraidRelations", "ST", 29,
  [ [ [ 1, 2, 1 ], [ 2, 1, 2 ] ], [ [ 2, 4, 2 ], [ 4, 2, 4 ] ], 
  [ [ 3, 4, 3 ], [ 4, 3, 4 ] ], [ [ 2, 3, 2, 3 ], [ 3, 2, 3, 2 ] ], 
  [ [ 1, 3 ], [ 3, 1 ] ], [ [ 1, 4 ], [ 4, 1 ] ], 
  [ [ 4, 3, 2, 4, 3, 2 ], [ 3, 2, 4, 3, 2, 4 ] ] ]);

CHEVIE.AddData("BraidRelations", "ST", 31,
  [ [ [ 1, 4, 1 ], [ 4, 1, 4 ] ], [ [ 2, 4, 2 ], [ 4, 2, 4 ] ], 
  [ [ 5, 3, 5 ], [ 3, 5, 3 ] ], [ [ 2, 5, 2 ], [ 5, 2, 5 ] ], 
  [ [ 1, 2, 3 ], [ 2, 3, 1 ] ], [ [ 2, 3, 1 ], [ 3, 1, 2 ] ], 
  [ [ 1, 5 ], [ 5, 1 ] ], [ [ 3, 4 ], [ 4, 3 ] ], [ [ 5, 4 ], [ 4, 5 ] ] ]);

CHEVIE.AddData("BraidRelations", "ST", 32,
  [ [ [ 1, 2, 1 ], [ 2, 1, 2 ] ], [ [ 2, 3, 2 ], [ 3, 2, 3 ] ], 
  [ [ 3, 4, 3 ], [ 4, 3, 4 ] ], [ [ 1, 3 ], [ 3, 1 ] ], 
  [ [ 1, 4 ], [ 4, 1 ] ], [ [ 2, 4 ], [ 4, 2 ] ] ]);

CHEVIE.AddData("BraidRelations", "ST", 33,
  [ [ [ 1, 2, 1 ], [ 2, 1, 2 ] ], [ [ 3, 2, 3 ], [ 2, 3, 2 ] ], 
  [ [ 4, 2, 4 ], [ 2, 4, 2 ] ], [ [ 4, 3, 4 ], [ 3, 4, 3 ] ], 
  [ [ 4, 5, 4 ], [ 5, 4, 5 ] ], [ [ 1, 3 ], [ 3, 1 ] ], 
  [ [ 1, 4 ], [ 4, 1 ] ], [ [ 1, 5 ], [ 5, 1 ] ], [ [ 2, 5 ], [ 5, 2 ] ], 
  [ [ 3, 5 ], [ 5, 3 ] ], [ [ 4, 2, 3, 4, 2, 3 ], [ 3, 4, 2, 3, 4, 2 ] ] ]);

CHEVIE.AddData("BraidRelations", "ST", 34,
  [ [ [ 1, 2, 1 ], [ 2, 1, 2 ] ], [ [ 3, 2, 3 ], [ 2, 3, 2 ] ], 
  [ [ 4, 2, 4 ], [ 2, 4, 2 ] ], [ [ 4, 3, 4 ], [ 3, 4, 3 ] ], 
  [ [ 4, 5, 4 ], [ 5, 4, 5 ] ], [ [ 1, 3 ], [ 3, 1 ] ], 
  [ [ 1, 4 ], [ 4, 1 ] ], [ [ 1, 5 ], [ 5, 1 ] ], [ [ 2, 5 ], [ 5, 2 ] ], 
  [ [ 3, 5 ], [ 5, 3 ] ], [ [ 5, 6, 5 ], [ 6, 5, 6 ] ], 
  [ [ 1, 6 ], [ 6, 1 ] ], [ [ 2, 6 ], [ 6, 2 ] ], [ [ 3, 6 ], [ 6, 3 ] ], 
  [ [ 4, 6 ], [ 6, 4 ] ], [ [ 4, 2, 3, 4, 2, 3 ], [ 3, 4, 2, 3, 4, 2 ] ] ]);

CHEVIE.AddData("BraidRelations", "imp", function(p, q, r)
  local b, res, i;
  # the braid relation of length o between i and j
  b := function(i, j, o)
    local w;
    w := function(i, j)
      return List([1..o], k-> i*(k mod 2) + j*((1-k) mod 2));
    end;
    return [w(i, j), w(j, i)];
  end;
  res := [];
  if q = 1 then
    if r >= 2 then 
      if p = 1 then 
        Add(res, b(1, 2, 3)); 
      else 
        Add(res, b(1, 2, 4));
      fi;
    fi;
    Append(res, List([3..r], i-> b(i, i-1, 3)));
    for i in [3..r] do 
      Append(res, List([1..i-2], j-> b(i, j, 2)));
    od;
  elif p = q then
    Add(res, b(1, 2, p));
    if r >= 3 then
      Append(res, [[[1,2,3,1,2,3], [3,1,2,3,1,2]], b(1, 3, 3), b(2, 3, 3)]);
    fi;
    Append(res, List([4..r], i-> b(i, i-1, 3)));
    for i in [4..r] do 
      Append(res, List([1..i-2], j-> b(i, j, 2)));
    od;
  else 
    Add(res, [[1,2,3], [2,3,1]]);
    i := b(2, 3, q-1);
    Add(res, [Concatenation([1,2], i[2]), Concatenation([3,1], i[1])]);
    if r >= 3 then
      if q <> 2 then 
        Add(res, [[2,3,4,2,3,4], [4,2,3,4,2,3]]);
      fi;
      Append(res, [b(2, 4, 3), b(3, 4, 3), b(1, 4, 2)]);
    fi;
    Append(res, List([5..r+1], i-> b(i, i-1, 3)));
    for i in [5..r+1] do 
      Append(res, List([1..i-2], j-> b(i, j, 2)));
    od;
  fi;
  return res;
end);
