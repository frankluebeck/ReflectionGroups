############################################################################
##  
#W  ReflectionName.g      GAP package ReflectionGroups          Frank Lübeck
##  
##  Names of the irreducible finite Coxeter groups. 
##  (Translated from the CHEVIE data files for GAP 3.)
##  
##  The functions get the rank (or the bond for type I) if this is not 
##  part of the key, then a record 'opt' and optionally the 'cartanType'. 
##  If 'opt.TeX' is true a TeX version of the name is returned, if 
##  'opt.arg' is true the arguments for 'CoxeterGroup' are returned as 
##  string.
##  

CHEVIE.AddData("ReflectionName", "A", function(r, opt)
  if opt.arg then 
    return Concatenation("\"A\",", String(r));
  elif opt.TeX then 
    return Concatenation("A_", TeXBracket(r));
  else 
    return Concatenation("A", String(r));
  fi;
end);

CHEVIE.AddData("ReflectionName", "B", function(r, opt, type...)
  local name, tname;
  if Length(type) > 0 then
    type := type[1];
  else
    type := 2;
  fi;
  if type = 2 then
    name := "B"; tname := "B";
  elif type = 1 then
    name := "C"; tname := "C";
  elif type = ER(2) then
    name := "Bsym"; tname := "B^{\\hbox{sym}}";
  else
    if opt.arg then
      return Concatenation("\"B?\",", String(r), ",", String(type));
    elif opt.TeX then
      return Concatenation("B^?_", TeXBracket(r), "(", String(type), ")");
    else
      return Concatenation("B?", String(r), "(", String(type), ")");
    fi;
  fi;
  if opt.arg then
    return Concatenation("\"", name, "\",", String(r));
  elif opt.TeX then
    return Concatenation(tname, "_", TeXBracket(r));
  else
    return Concatenation(name, String(r));
  fi;
end);

CHEVIE.AddData("ReflectionName", "D", function(r, opt)
  if opt.arg then 
    return Concatenation("\"D\",", String(r));
  elif opt.TeX then 
    return Concatenation("D_", TeXBracket(r));
  else 
    return Concatenation("D", String(r));
  fi;
end);

CHEVIE.AddData("ReflectionName", "E", function(r, opt)
  if opt.arg then 
    return Concatenation("\"E\",", String(r));
  elif opt.TeX then 
    return Concatenation("E_", String(r));
  else 
    return Concatenation("E", String(r));
  fi;
end);

CHEVIE.AddData("ReflectionName", "H", function(r, opt)
  if opt.arg then 
    return Concatenation("\"H\",", String(r));
  elif opt.TeX then 
    return Concatenation("H_", String(r));
  else 
    return Concatenation("H", String(r));
  fi;
end);

# generic for F4 and G2 with possible cartanType
BindGlobal("CHEVIE_ReflectionNameFG", function(s, r, symtype)
  return function(opt, type...)
    local q;
    if Length(type) > 0 then
      type := type[1];
    else
      type := 1;
    fi;
    if type = 1 then
      if opt.arg then 
        return Concatenation("\"", s, "\",", String(r));
      elif opt.TeX then 
        return Concatenation(s, "_", String(r));
      else 
        return Concatenation(s, String(r));
      fi;
    elif type = symtype then
      if opt.arg then 
        return Concatenation("\"", s, "sym\",", String(r));
      elif opt.TeX then 
        return Concatenation(s, "_{\\hbox{sym}", String(r), "}");
      else 
        return Concatenation(s, "sym", String(r));
      fi;
    else
      q := String(type^2/symtype^2);
      if opt.arg then 
        return Concatenation("\"", s, "?\",", String(r), ",", String(type));
      elif opt.TeX then 
        return Concatenation(s, "_", String(r), "(", q, ")");
      else 
        return Concatenation(s, String(r), "(", q, ")");
      fi;
    fi;
  end;
end);
CHEVIE.AddData("ReflectionName", "F", 4, CHEVIE_ReflectionNameFG("F", 4, ER(2)));
CHEVIE.AddData("ReflectionName", "G", 2, CHEVIE_ReflectionNameFG("G", 2, ER(3)));

CHEVIE.AddData("ReflectionName", "I", function(bond, opt, type...)
  local sym, q;
  sym := E(2*bond) + E(2*bond)^-1;
  if Length(type) > 0 then 
    type := type[1];
  elif bond mod 2 = 0 then 
    type := 1;
  else 
    type := sym;
  fi;
  if type = 1 or (type = sym and bond mod 2 = 1) then
    if opt.arg then 
      return Concatenation("\"I\",2,", String(bond));
    elif opt.TeX then 
      return Concatenation("I_2(", String(bond), ")");
    else 
      return Concatenation("I2(", String(bond), ")");
    fi;
  elif type = sym then
    if opt.arg then 
      return Concatenation("\"Isym\",2,", String(bond));
    elif opt.TeX then 
      return Concatenation("I_{\\hbox{sym}2}(", String(bond), ")");
    else 
      return Concatenation("Isym2(", String(bond), ")");
    fi;
  else
    q := String(type^2/(2+E(bond)+E(bond)^-1));
    if opt.arg then 
      return Concatenation("\"I?\",2,", String(bond), ",", String(type));
    elif opt.TeX then 
      return Concatenation("I_?(", q, ")(", String(bond), ")");
    else 
      return Concatenation("I?(", q, ")(", String(bond), ")");
    fi;
  fi;
end);

# exceptional complex reflection groups by Shephard-Todd number
CHEVIE.AddData("ReflectionName", "ST", function(n, opt)
  if opt.arg then 
    return String(n);
  elif opt.TeX then 
    return Concatenation("G_{", String(n), "}");
  else 
    return Concatenation("G", String(n));
  fi;
end);

# the groups G(p,q,r)
CHEVIE.AddData("ReflectionName", "imp", function(p, q, r, opt)
  if opt.arg then 
    return Concatenation(String(p), ",", String(q), ",", String(r));
  fi;
  if r = 1 and q = 1 then 
    if opt.TeX then 
      return Concatenation("Z_{", String(p), "}");
    else 
      return Concatenation("Z", String(p));
    fi;
  fi;
  if opt.TeX then 
    return Concatenation("G_{", String(p), ",", String(q), ",", String(r), 
                         "}");
  else 
    return Concatenation("G", IntListToString([p, q, r]));
  fi;
end);
