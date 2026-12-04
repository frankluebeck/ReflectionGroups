############################################################################
##  
#W  PrintDiagram.g        GAP package ReflectionGroups          Frank Lübeck
##  
##  Functions which print the Dynkin/Coxeter diagram of irreducible finite 
##  Coxeter groups. (Translated from the CHEVIE data files for GAP 3.)
##  
##  The functions get the rank (or the bond for type I) if this is not part
##  of the key, then the list of labels of the nodes, a title and 
##  optionally the 'cartanType'.
##  

CHEVIE.AddData("PrintDiagram", "A", function(r, indices, title)
  Print(title, " ", JoinStringsWithSeparator(List(indices, String), " - "), 
        "\n");
end);

CHEVIE.AddData("PrintDiagram", "B", function(r, indices, title, type...)
  local i;
  if Length(type) > 0 then
    type := type[1];
  else
    type := 2;
  fi;
  Print(title, " ");
  if type = 1 then 
    Print(indices[1], " >=> ", indices[2]);
  elif type = 2 then 
    Print(indices[1], " <=< ", indices[2]);
  elif type = ER(2) then 
    Print(indices[1], " = ", indices[2]);
  else 
    Print(indices[1], " ?=? ", indices[2]);
  fi;
  for i in [3..r] do 
    Print(" - ", indices[i]);
  od;
  Print("\n");
end);

CHEVIE.AddData("PrintDiagram", "D", function(r, indices, title)
  local s, i;
  s := ListWithIdenticalEntries(Length(title)+1, ' ');
  Print(title, " ", indices[1], "\n");
  Print(s, " \\\n", s, "  ", indices[3]);
  for i in [4..r] do 
    Print(" - ", indices[i]);
  od;
  Print("\n");
  Print(s, " /\n", s, indices[2], "\n");
end);

CHEVIE.AddData("PrintDiagram", "E", function(r, indices, title)
  local c, i;
  # column of node indices[4]
  c := Length(title) + Length(String(indices[1])) + 
       Length(String(indices[3])) + 7;
  Print(title, ListWithIdenticalEntries(c-Length(title), ' '), 
        indices[2], "\n");
  Print(ListWithIdenticalEntries(c, ' '), "|\n");
  Print(ListWithIdenticalEntries(Length(title)+1, ' '), indices[1]);
  for i in [3..r] do 
    Print(" - ", indices[i]);
  od;
  Print("\n");
end);

CHEVIE.AddData("PrintDiagram", "F", 4, function(indices, title, type...)
  if Length(type) > 0 then
    type := type[1];
  else
    type := 1;
  fi;
  Print(title, " ", indices[1], " - ", indices[2]);
  if type = 1 then 
    Print(" >=> ");
  elif type = ER(2) then 
    Print(" = ");
  else 
    Print(" ?=? ");
  fi;
  Print(indices[3], " - ", indices[4], "\n");
end);

CHEVIE.AddData("PrintDiagram", "G", 2, function(indices, title, type...)
  if Length(type) > 0 then
    type := type[1];
  else
    type := 1;
  fi;
  Print(title, " ", indices[1]);
  if type = 1 then 
    Print(" >>> ");
  elif type = ER(3) then 
    Print(" =6= ");
  else 
    Print(" ?6? ");
  fi;
  Print(indices[2], "\n");
end);

CHEVIE.AddData("PrintDiagram", "H", function(r, indices, title)
  local i;
  Print(title, ListWithIdenticalEntries(Length(String(indices[1]))+2, ' '), 
        "5\n");
  Print(ListWithIdenticalEntries(Length(title)+1, ' '), indices[1]);
  for i in [2..r] do
    Print(" - ", indices[i]);
  od;
  Print("\n");
end);

CHEVIE.AddData("PrintDiagram", "I", function(bond, indices, title, type...)
  local sym;
  sym := E(2*bond) + E(2*bond)^-1;
  if Length(type) > 0 then
    type := type[1];
  else
    type := sym;
  fi;
  Print(title, " ");
  if type = sym then 
    Print(indices[1], " -", bond, "- ", indices[2], "\n");
  elif type = 1 then  
    Print(indices[1], " >", bond, "> ", indices[2], "\n");
  else 
    Print(indices[1], " ?", bond, "? ", indices[2], "\n");
  fi;
end);

# exceptional complex reflection groups by Shephard-Todd number
CHEVIE.AddData("PrintDiagram", "ST", function(ST, indices, title)
  local spaces, s, f;
  spaces := n-> ListWithIdenticalEntries(Maximum(n, 0), ' ');
  f := function(arg...)
    return IntListToString(indices{arg});
  end;
  Print(title, " ");
  s := Concatenation("\n", spaces(Length(title)-1));
  if ST = 4 then 
    Print(f(1), "(3)--", f(2), "(3)");
  elif ST = 5 then 
    Print(f(1), "(3)==", f(2), "(3)");
  elif ST = 6 then 
    Print(f(1), "--6--", f(2), "(3)");
  elif ST = 7 then 
    Print(f(2), "(3)", s, " /3\\", s, f(1), "---", f(3), "(3) ",
          f(1,2,3), "=", f(2,3,1), "=", f(3,1,2));
  elif ST = 8 then 
    Print(f(1), "(4)--", f(2), "(4)");
  elif ST = 9 then 
    Print(f(1), "--6--", f(2), "(4)");
  elif ST = 10 then 
    Print(f(1), "(3)==", f(2), "(4)");
  elif ST = 11 then 
    Print(f(2), "(3)", s, " /3\\", s, f(1), "---", f(3), "(4) ",
          f(1,2,3), "=", f(2,3,1), "=", f(3,1,2));
  elif ST = 12 then 
    Print(f(2), s, " /4\\", s, f(1), "---", f(3), " ",
          f(1,2,3,1), "=", f(2,3,1,2), "=", f(3,1,2,3));
  elif ST = 13 then 
    Print(f(1), s, " / \\", s, f(3), "---", f(2), " ",
          f(2,3,1,2), "=", f(3,1,2,3), " ", f(1,2,3,1,2), "=", 
          f(3,1,2,3,1));
  elif ST = 14 then 
    Print(f(1), "--8--", f(2), "(3)");
  elif ST = 15 then 
    Print(f(1), s, " /5", s, f(3), s, " \\", s, "  ", f(2), "(3) ",
          f(1,2,3), "=", f(3,1,2), " ", f(2,3,1,2,1), "=", f(3,1,2,1,2));
  elif ST = 16 then 
    Print(f(1), "(5)--", f(2), "(5)");
  elif ST = 17 then 
    Print(f(1), "--6--", f(2), "(5)");
  elif ST = 18 then 
    Print(f(1), "(3)==", f(2), "(5)");
  elif ST = 19 then 
    Print(f(2), "(3)", s, " /3\\", s, f(1), "---", f(3), "(5) ",
          f(1,2,3), "=", f(2,3,1), "=", f(3,1,2));
  elif ST = 20 then 
    Print(f(1), "(3)--5--", f(2), "(3)");
  elif ST = 21 then 
    Print(f(1), "--10--", f(2), "(3)");
  elif ST = 22 then 
    Print(f(2), s, " /5\\", s, f(1), "---", f(3), " ",
          f(1,2,3,1,2), "=", f(2,3,1,2,3), "=", f(3,1,2,3,1));
  elif ST = 24 then
    s := spaces(Length(title)-1);
    Print(indices[1], "\n", s, " / \\\n", s, indices[2], "===", indices[3], 
          "  ", f(2,3,1,2,3,1,2,3,1), "=", f(3,2,3,1,2,3,1,2,3));
  elif ST = 25 then
    Print(indices[1], "(3)--(3)", indices[2], "--(3)", indices[3]);
  elif ST = 26 then
    Print(indices[1], "==(3)", indices[2], "--(3)", indices[3]);
  elif ST = 27 then
    s := spaces(Length(title)-1);
    Print(indices[1], "\n", s, " / \\\n", s, indices[2], "===", indices[3], 
          "  ", f(3,2,3,1,2,3,1,2,3,1,2,3), "=", f(2,3,1,2,3,1,2,3,1,2,3,2));
  elif ST = 29 then
    s := spaces(Length(title)-3);
    Print(s, "  ", indices[4], "\n", "     /\"\\\n", s, indices[1], "---", 
          indices[2], "===", indices[3], " ", f(4,3,2,4,3,2), "=", 
          f(3,2,4,3,2,4));
  elif ST = 31 then
    s := spaces(Length(title));
    Print(indices[4], " - ", indices[2], " - ", indices[5], "\n",
          s, "  \\ /3\\ /\n", s, "   ", indices[1], " - ", indices[3], 
          "     i.e. A_5 on ", f(1,4,2,5,3), " plus ", f(1,2,3), "=", 
          f(2,3,1), "=", f(3,1,2));
  elif ST = 32 then
    Print(indices[1], "(3)--(3)", indices[2], "--(3)", indices[3], "--(3)",
          indices[4]);
  elif ST = 33 then
    s := spaces(Length(title)-5);
    Print("    ", indices[3], "\n       /^\\\n", s, indices[1], "---", 
          indices[2], "---", indices[4], "---", indices[5], " ", 
          f(4,2,3,4,2,3), "=", f(3,4,2,3,4,2));
  elif ST = 34 then
    s := spaces(Length(title)-5);
    Print(s, "  ", indices[3], "\n       /^\\\n", s, indices[1], "---", 
          indices[2], "---", indices[4], "---", indices[5], "---", 
          indices[6], " ", f(4,2,3,4,2,3), "=", f(3,4,2,3,4,2));
  fi;
  Print("\n");
end);

# the groups G(p,q,r)
CHEVIE.AddData("PrintDiagram", "imp", function(p, q, r, indices, title)
  local spaces, rjust, indent, g, br, j, k;
  spaces := n-> ListWithIdenticalEntries(Maximum(n, 0), ' ');
  rjust := function(x, n)
    x := String(x);
    return Concatenation(spaces(n - Length(x)), x);
  end;
  Print(title, " ");
  indent := Length(title) + 1;
  g := i-> spaces(indent - i);
  if q = 1 then
    Print(indices[1], "(", p, ")");
    if Length(indices) > 1 then 
      Print("==");
    fi;
    Print(JoinStringsWithSeparator(List(indices{[2..Length(indices)]}, 
                                        String), "--"), "\n");
  elif p = q then
    Print(indices[1], "\n", g(0), "|\\\n");
    if p <> 3 then 
      Print(rjust(p, indent));
    else 
      Print(g(0));
    fi;
    Print("|=", indices[3]);
    for j in [4..r] do 
      Print(" - ", indices[j]);
    od;
    Print("\n");
    Print(g(0), "|/\n", g(0), indices[2], "\n");
  elif q = 2 then
    Print(indices[2], "\n", g(2), "/3|");
    if r >= 3 then 
      Print("\\");
    fi;
    Print("\n");
    if p/q > 2 then 
      Print(g(Length(String(p/q))+5), "(", p/q, ")");
    else 
      Print(g(3));
    fi;
    Print(indices[1], "  | ");
    for j in [3..r] do 
      Print(indices[j+1]);
      if j <> r then 
        Print("-");
      fi;
    od;
    Print("\n", g(2), "\\ |");
    if r >= 3 then 
      Print("/");
    fi;
    Print("\n", rjust(indices[3], indent+1), "   ", 
          IntListToString(indices{[1,2,3]}), "=",
          IntListToString(indices{[2,3,1]}), "=",
          IntListToString(indices{[3,1,2]}), "\n");
  else
    Print(indices[2], "\n", g(2), "/", q+1, " ");
    if r >= 3 then 
      Print("\\");
    fi;
    Print("\n");
    if p/q > 2 then 
      Print(g(Length(String(p/q))+5), "(", p/q, ")");
    else 
      Print(g(3));
    fi;
    Print(indices[1], "   ");
    if r >= 3 then 
      Print("=");
    fi;
    for j in [3..r] do 
      Print(indices[j+1]);
      if j <> r then 
        Print("-");
      fi;
    od;
    Print("\n", g(2), "\\  ");
    if r >= 3 then 
      Print("/");
    fi;
    Print("\n", rjust(indices[3], indent+1));
    br := CHEVIE.GetData("BraidRelations", "imp", p, q, r);
    for k in [1..Minimum(3, r)] do
      Print("   ", IntListToString(indices{br[k][1]}), "=", 
            IntListToString(indices{br[k][2]}));
    od;
    Print("\n");
  fi;
end);
