############################################################################
##
#W  DataTree.gi           GAP package ReflectionGroups          Frank Lübeck
##
##  The files DataTree.g{d,i}  contain utilities to manage data collections
##  arranged in a tree, with the possibility to load parts of the data only
##  when they are needed.
##

############################################################################
##
##  Load info objects
##
##  An IsLoadInfo object contains a function and its arguments for a call
##  that should bind the missing data. The third entry is 'false' until
##  the load was started.

BindGlobal("LoadInfoType", NewType(NewFamily("LoadInfoFamily"),
                           IsPositionalObjectRep and IsLoadInfo));

###########################################################################
##
##  <#GAPDoc Label="LoadInfo">
##  <ManSection >
##  <Oper Name="LoadInfo" Arg="f, args" Label="for function and arguments"/>
##  <Oper Name="LoadInfo" Arg="pkgname, fname" Label="for package file"/>
##  <Oper Name="Load" Arg="li" />
##  <Filt Name="IsLoadInfo" Arg="obj" Type="category"/>
##  <Returns>an object in <Ref Filt="IsLoadInfo"/>, nothing</Returns>
##  <Description>
##  A  <E>load  info</E> object  is  a  placeholder  in a  data  tree  (see
##  <Ref Func="NewDataTree"/>) for  data which are  not yet in  the session.
##  It  stores  a  function <A>f</A>  and  a  list  <A>args</A>  of  arguments,
##  <Ref Oper="Load"/> calls <A>f</A> with these arguments. The call must
##  replace the placeholder in the data tree by the actual data. <P/>
##
##  The   second  variant   is   a  shortcut   for   <C>LoadInfo(ReadPackage,
##  [pkgname, fname])</C>.  <P/>
##
##  A load info object is only loaded once. Usually, the same load info object
##  is a placeholder in several places of a data tree, namely for all data that
##  are bound by the call of <A>f</A>.
##
##  <Example><![CDATA[
##  gap> li := LoadInfo(function(a) Print("loading ",a,"\n"); end, [17]);
##  <load info>
##  gap> Load(li);
##  loading 17
##  gap> Load(li);
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
InstallMethod(LoadInfo, ["IsFunction", "IsList"], function(f, args)
  return Objectify(LoadInfoType, [f, args, false]);
end);

InstallOtherMethod(LoadInfo, ["IsString", "IsString"],
function(pkgname, fname)
  return LoadInfo(ReadPackage, [pkgname, fname]);
end);

InstallMethod(ViewString, ["IsLoadInfo"], l-> "<load info>");
InstallMethod(ViewObj, ["IsLoadInfo"], function(l)
  Print(ViewString(l));
end);

InstallMethod(PrintString, ["IsLoadInfo"], function(l)
  return Concatenation("LoadInfo(", NameFunction(l![1]), ", ",
                       String(l![2]), ")");
end);
InstallMethod(PrintObj, ["IsLoadInfo"], function(l)
  Print(PrintString(l));
end);

##  The recording of paths in data trees, used by GenerateDataIndexFile.
##  If 'tree' is a data tree, then calls of AddDataTree and JoinDataTree
##  for this tree store the paths in 'paths'.
BindGlobal("DataTreeRecording", rec(tree := fail, paths := []));

InstallMethod(Load, ["IsLoadInfo"], function(l)
  local save;
  if l![3] = true then
    return;
  fi;
  l![3] := true;
  # no recording of paths for data loaded as side effect
  save := DataTreeRecording.tree;
  DataTreeRecording.tree := fail;
  CallFuncList(l![1], l![2]);
  DataTreeRecording.tree := save;
end);

############################################################################
##
##  Data trees
##
BindGlobal("DataTreeType", NewType(NewFamily("DataTreeFamily"),
                           IsDataTree and IsComponentObjectRep));

###########################################################################
##
##  <#GAPDoc Label="NewDataTree">
##  <ManSection >
##  <Func Name="NewDataTree" Arg="" />
##  <Filt Name="IsDataTree" Arg="obj" Type="category"/>
##  <Func Name="AddDataTree" Arg="tree, key1[, key2, ...], val" />
##  <Func Name="JoinDataTree" Arg="tree[, key1, ...], r" />
##  <Func Name="GetDataTree" Arg="tree, key1[, key2, ...]" />
##  <Func Name="RawDataTree" Arg="tree[, key1, ...]" />
##  <Meth Name="AsRecord" Arg="tree" Label="for data trees"/>
##  <Returns>a new data tree, nothing, a value or <K>fail</K>, a record
##  </Returns>
##  <Description>
##  A data tree is similar to a record whose components can again be
##  data trees. The keys of a data tree are strings or integers (the latter
##  are converted to strings). The nodes which are not data trees are called
##  <E>leaves</E> of the tree. A data tree is never displayed with all its
##  content, so that it is no problem to store large amounts of data in it.
##  <P/>
##
##  <Ref Func="NewDataTree"/> returns a new empty data tree. <P/>
##
##  <Ref  Func="AddDataTree"/> stores  the value  <A>val</A> in  <A>tree</A>
##  under  the  path  <A>key1</A>,  <A>key2</A>,  ...  ,  missing  nodes  on
##  the  path  are  created.  Each key  can  also  be  a  list  of  keys,
##  then  <A>val</A> is  stored  for each  of  these  keys. Existing  values
##  are  overwritten.  If  a  node  on  the  path  is  a  <Ref
##  Filt="IsLoadInfo"/> object, it is loaded first.<P/>
##
##  <Ref  Func="JoinDataTree"/> adds  the components  of a  record or  data
##  tree <A>r</A> recursively  to the node of <A>tree</A>  under the given
##  path  (which  is created  if  necessary).  Records  in <A>r</A>  become
##  data  trees. This  is  useful to  add  whole subtrees  of  data at  once.
##  <P/>
##
##  <Ref Func="GetDataTree"/>  returns data  stored in <A>tree</A>.  It walks
##  down  the tree  along the  keys  <A>key1</A>, <A>key2</A>,  ... and  has
##  the following rules:
##  <List>
##  <Item>
##  If a node in  <Ref Filt="IsLoadInfo"/> is reached, it is loaded first.
##  </Item>
##  <Item>
##  If  a  data tree  is  reached  and  the  next key  is  not  bound in  it,
##  but  it  has  a  component <C>"_default"</C>,  then  this  component  is
##  taken  instead (and  the  key  is not  used).  Without  such a  default
##  <K>fail</K> is returned.
##  </Item>
##  <Item>
##  If a function  is reached and there are keys left,  then the function
##  is called with the remaining keys as arguments and the result is returned
##  (if the function returns nothing, then <Ref Func="GetDataTree"/> also
##  returns nothing).
##  This way, keys and arguments for functions are handled in a uniform way. For
##  example, data for the Coxeter types A_n can be stored as one function of
##  the rank <M>n</M>.
##  </Item>
##  <Item>
##  If any other leaf is reached, it is returned, the remaining keys are
##  ignored (this is for data which do not depend on further arguments).
##  </Item>
##  <Item>
##  If all keys are used, the node reached is returned, except if it is a
##  function, then it is called without arguments and the result is
##  returned (use <Ref Func="RawDataTree"/> to get the function itself).
##  </Item>
##  </List>
##  <P/>
##
##  <Ref Func="RawDataTree"/> returns the node under the given path, it does
##  not call functions, does not use defaults and does not load anything;
##  it returns <K>fail</K> if the path does not exist. If a load info object
##  is reached on the path it is returned.
##  <P/>
##  
##  <Ref Meth="AsRecord" Label="for data trees"/> returns a record with the
##  same content as <A>tree</A>, where all subtrees are converted to 
##  records. Nothing is loaded, placeholders appear as load info objects.
##  This is useful to look at what is stored in (a part of) a data tree.
##
##  <Example><![CDATA[
##  gap> t := NewDataTree();
##  <data tree>
##  gap> AddDataTree(t, "Size", "E", 6, 51840);
##  gap> AddDataTree(t, "Size", "A", n-> Factorial(n+1));
##  gap> AddDataTree(t, "Size", ["H", "I"], "_default", "see elsewhere");
##  gap> JoinDataTree(t, "Size", rec(G := rec(2 := 12), F := rec(4 := 1152)));
##  gap> GetDataTree(t, "Size", "E", 6);
##  51840
##  gap> GetDataTree(t, "Size", "A", 5);
##  720
##  gap> GetDataTree(t, "Size", "H", 4);
##  "see elsewhere"
##  gap> GetDataTree(t, "Size", "E", 9);
##  fail
##  gap> RawDataTree(t, "Size", "A");
##  function( n ) ... end
##  gap> AsRecord(RawDataTree(t, "Size", "E"));
##  rec( 6 := 51840 )
##  gap> AsRecord(RawDataTree(t, "Size", "H"));
##  rec( _default := "see elsewhere" )
##  gap> Display(t);
##  data tree
##    Size
##      A
##      E
##        6
##      F
##        4
##      G
##        2
##      H
##        _default
##      I
##        _default
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
InstallGlobalFunction(NewDataTree, function()
  return Objectify(DataTreeType, rec());
end);

InstallMethod(ViewString, ["IsDataTree"], t-> "<data tree>");
InstallMethod(ViewObj, ["IsDataTree"], function(t)
  Print(ViewString(t));
end);
InstallMethod(PrintObj, ["IsDataTree"], function(t)
  Print(ViewString(t));
end);

##  for recursion with indentation
InstallOtherMethod(DisplayString, ["IsDataTree", "IsString"],
function(t, ind)
  local res, c;
  res := "";
  for c in SortedList(NamesOfComponents(t)) do
    Append(res, ind);
    Append(res, c);
    Add(res, '\n');
    if IsDataTree(t!.(c)) then
      Append(res, DisplayString(t!.(c), Concatenation(ind, "  ")));
    fi;
  od;
  return res;
end);
InstallMethod(DisplayString, ["IsDataTree"], function(t)
  return Concatenation("data tree\n", DisplayString(t, "  "));
end);
InstallMethod(Display, ["IsDataTree"], function(t)
  Print(DisplayString(t));
end);

##  data tree as record (not loading anything)
InstallMethod(AsRecord, ["IsDataTree"], function(t)
  local res, c;
  res := rec();
  for c in NamesOfComponents(t) do
    if IsDataTree(t!.(c)) then
      res.(c) := AsRecord(t!.(c));
    else
      res.(c) := t!.(c);
    fi;
  od;
  return res;
end);

##  utility: is this a list of keys (and not a single key)
BindGlobal("DataTreeIsKeyList", c-> IsList(c) and not IsString(c));

##  utility: the node t!.(c) as a data tree, creating it if necessary and
##  loading a load info object found there
BindGlobal("DataTreeSubTree", function(t, c)
  local n;
  if not IsBound(t!.(c)) then
    t!.(c) := NewDataTree();
  fi;
  n := t!.(c);
  if IsLoadInfo(n) then
    Load(n);
    if IsLoadInfo(t!.(c)) then
      # loading is in progress or did not bind data here
      t!.(c) := NewDataTree();
    fi;
    n := t!.(c);
  fi;
  if not IsDataTree(n) then
    Error("data tree: the key ", c, " leads to a leaf, not to a subtree");
  fi;
  return n;
end);

##  utility: record a path if this tree is currently recorded
BindGlobal("DataTreeRecordPath", function(tree, path)
  if IsIdenticalObj(tree, DataTreeRecording.tree) then
    Add(DataTreeRecording.paths, List(path, String));
  fi;
end);

InstallGlobalFunction(AddDataTree, function(tree, arg...)
  local add;
  if Length(arg) < 2 then
    Error("AddDataTree: need at least one key and a value");
  fi;
  # t: current node, path: keys used so far, l: remaining keys and value
  add := function(t, path, l)
    local c, cc;
    c := l[1];
    if DataTreeIsKeyList(c) then
      for cc in c do
        add(t, path, Concatenation([cc], l{[2..Length(l)]}));
      od;
    elif Length(l) = 2 then
      t!.(c) := l[2];
      DataTreeRecordPath(tree, Concatenation(path, [c]));
    else
      add(DataTreeSubTree(t, c), Concatenation(path, [c]),
          l{[2..Length(l)]});
    fi;
  end;
  add(tree, [], arg);
end);

InstallGlobalFunction(JoinDataTree, function(tree, arg...)
  local join, keys, r, t, c;
  join := function(t, r)
    local names, n, v;
    if IsRecord(r) then
      names := RecNames(r);
    else
      names := NamesOfComponents(r);
    fi;
    for n in names do
      if IsRecord(r) then
        v := r.(n);
      else
        v := r!.(n);
      fi;
      if IsRecord(v) or IsDataTree(v) then
        join(DataTreeSubTree(t, n), v);
      else
        t!.(n) := v;
      fi;
    od;
  end;
  keys := arg{[1..Length(arg)-1]};
  r := arg[Length(arg)];
  if not (IsRecord(r) or IsDataTree(r)) then
    Error("JoinDataTree: last argument must be a record or data tree");
  fi;
  if ForAny(keys, DataTreeIsKeyList) then
    Error("JoinDataTree: lists of keys not supported");
  fi;
  t := tree;
  for c in keys do
    t := DataTreeSubTree(t, c);
  od;
  join(t, r);
  DataTreeRecordPath(tree, keys);
end);

InstallGlobalFunction(GetDataTree, function(tree, arg...)
  local t, l, i, c;
  t := tree;
  l := Length(arg);
  i := 1;
  while i <= l do
    if IsDataTree(t) then
      c := arg[i];
      if IsBound(t!.(c)) then
        if IsLoadInfo(t!.(c)) then
          Load(t!.(c));
          if IsLoadInfo(t!.(c)) then
            Info(InfoWarning, 1, "Cannot load data from ", t!.(c));
            return fail;
          fi;
        fi;
        t := t!.(c);
        i := i+1;
      elif IsBound(t!._default) then
        t := t!._default;
      else
        return fail;
      fi;
    elif IsFunction(t) then
      # the function may not return a value (e.g., if it prints something)
      t := CallFuncListWrap(t, arg{[i..l]});
      if Length(t) = 0 then
        return;
      fi;
      return t[1];
    else
      return t;
    fi;
  od;
  if IsFunction(t) then
    t := CallFuncListWrap(t, []);
    if Length(t) = 0 then
      return;
    fi;
    return t[1];
  fi;
  return t;
end);

InstallGlobalFunction(RawDataTree, function(tree, arg...)
  local t, c;
  t := tree;
  for c in arg do
    if IsLoadInfo(t) then
      return t;
    elif not (IsDataTree(t) and IsBound(t!.(c))) then
      return fail;
    fi;
    t := t!.(c);
  od;
  return t;
end);

###########################################################################
##
##  <#GAPDoc Label="LeafPathsDataTree">
##  <ManSection >
##  <Func Name="LeafPathsDataTree" Arg="tree" />
##  <Func Name="AddLoadInfoDataTree" Arg="tree, li, paths" />
##  <Returns>a list of paths, nothing</Returns>
##  <Description>
##  <Ref Func="LeafPathsDataTree"/> returns the list of paths (lists of
##  keys) to the leaves of the data tree <A>tree</A>. Nothing is loaded.
##  <P/>
##
##  <Ref Func="AddLoadInfoDataTree"/>  puts the  load info  object <A>li</A>
##  (see <Ref  Oper="LoadInfo" Label="for  function and arguments"/>)  as a
##  placeholder  at each  path in  the  list <A>paths</A>  in <A>tree</A>.
##  Nothing is loaded by this function, existing load info objects on
##  the paths are overwritten by subtrees.
##
##  <Example><![CDATA[
##  gap> t := NewDataTree();;
##  gap> li := LoadInfo(function()
##  >   AddDataTree(t, "Size", "B", n-> 2^n*Factorial(n));
##  >   AddDataTree(t, "Size", "D", n-> 2^(n-1)*Factorial(n));
##  > end, []);;
##  gap> AddLoadInfoDataTree(t, li, [["Size", "B"], ["Size", "D"]]);
##  gap> LeafPathsDataTree(t);
##  [ [ "Size", "B" ], [ "Size", "D" ] ]
##  gap> RawDataTree(t, "Size", "D");
##  <load info>
##  gap> GetDataTree(t, "Size", "B", 3);
##  48
##  gap> RawDataTree(t, "Size", "D");
##  function( n ) ... end
##  ]]></Example>
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
InstallGlobalFunction(LeafPathsDataTree, function(tree)
  local res, c, p;
  res := [];
  for c in SortedList(NamesOfComponents(tree)) do
    if IsDataTree(tree!.(c)) then
      for p in LeafPathsDataTree(tree!.(c)) do
        Add(res, Concatenation([c], p));
      od;
    else
      Add(res, [c]);
    fi;
  od;
  return res;
end);

InstallGlobalFunction(AddLoadInfoDataTree, function(tree, li, paths)
  local p, t, c;
  for p in paths do
    t := tree;
    for c in p{[1..Length(p)-1]} do
      if not (IsBound(t!.(c)) and IsDataTree(t!.(c))) then
        t!.(c) := NewDataTree();
      fi;
      t := t!.(c);
    od;
    t!.(p[Length(p)]) := li;
  od;
end);

###########################################################################
##
##  <#GAPDoc Label="GenerateDataIndexFile">
##  <ManSection >
##  <Func Name="GenerateDataIndexFile" Arg="pkgname, reldir[, files]" />
##  <Returns>nothing</Returns>
##  <Description>
##  This utility is for developers who  add data files to a package. Data
##  files contain calls of <C>CHEVIE.AddData</C> and
##  <C>CHEVIE.JoinData</C>, see <Ref Sect="sec:CHEVIEDATA"/>.
##  <P/>
##
##  The  arguments are  the name  <A>pkgname</A>  of a  package, a  directory
##  <A>reldir</A> relative  to the  package root  and optionally  a list
##  <A>files</A> of file  names in that directory (the default is all files
##  with  extension  <C>.g</C>  except  <C>index.g</C>). The  files  are
##  read and  the paths in <C>CHEVIE.DATA</C> to the data bound in each file
##  are recorded. A file <C>index.g</C> in directory <A>reldir</A> is written
##  which contains for each file a call of <C>CHEVIE.AddLoadInfo</C>.
##  Reading <C>index.g</C> binds load info objects for all these paths,
##  such that the data files are only read when some of their data are
##  needed. <P/>
##
##  A path recorded for one file must not be a proper prefix of a path
##  recorded for another file, otherwise an error is signalled.
##  </Description>
##  </ManSection>
##  <#/GAPDoc>
##
InstallGlobalFunction(GenerateDataIndexFile, function(pkgname, reldir, files...)
  local dir, isprefix, all, fn, paths, min, out, f, a, b, p;
  dir := DirectoriesPackageLibrary(pkgname, reldir);
  if Length(dir) = 0 then
    Error("GenerateDataIndexFile: no directory ", reldir,
          " in package ", pkgname);
  fi;
  dir := dir[1];
  if Length(files) = 0 then
    files := Filtered(DirectoryContents(dir), a-> a <> "index.g" and
                      Length(a) > 2 and EndsWith(a, ".g"));
    Sort(files);
  else
    files := files[1];
  fi;
  isprefix := function(a, b)
    return Length(a) < Length(b) and a = b{[1..Length(a)]};
  end;

  all := [];
  for f in files do
    fn := Concatenation(reldir, "/", f);
    DataTreeRecording.tree := CHEVIE.DATA;
    DataTreeRecording.paths := [];
    ReadPackage(pkgname, fn);
    paths := Set(DataTreeRecording.paths);
    DataTreeRecording.tree := fail;
    DataTreeRecording.paths := [];
    # keep only minimal paths
    min := Filtered(paths, a-> not ForAny(paths, b-> isprefix(b, a)));
    Add(all, [fn, min]);
  od;

  # check for prefix relations between files
  for a in all do
    for b in all do
      if not IsIdenticalObj(a, b) then
        for p in a[2] do
          if ForAny(b[2], x-> isprefix(p, x) or x = p) then
            Error("GenerateDataIndexFile: path ", p, " of file ", a[1],
                  " conflicts with file ", b[1]);
          fi;
        od;
      fi;
    od;
  od;

  out := OutputTextFile(Filename(dir, "index.g"), false);
  if out = fail then
    Error("GenerateDataIndexFile: cannot write ", Filename(dir, "index.g"));
  fi;
  SetPrintFormattingStatus(out, false);
  AppendTo(out,
    "##  This file is generated by GenerateDataIndexFile, do not edit.\n\n");
  for a in all do
    if Length(a[2]) > 0 then
      AppendTo(out, "CHEVIE.AddLoadInfo(\"", pkgname, "\", \"", a[1],
               "\", [\n");
      for p in a[2] do
        AppendTo(out, "  ", p);
        if not IsIdenticalObj(p, a[2][Length(a[2])]) then
          AppendTo(out, ",");
        fi;
        AppendTo(out, "\n");
      od;
      AppendTo(out, "]);\n\n");
    fi;
  od;
  CloseStream(out);
end);
