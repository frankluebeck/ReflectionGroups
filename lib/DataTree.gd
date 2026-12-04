############################################################################
##
#W  DataTree.gd           GAP package ReflectionGroups          Frank Lübeck
##
##  The files DataTree.g{d,i}  contain utilities to manage data collections
##  arranged in a tree, with the possibility to load parts of the data only
##  when they are needed.
##

##  placeholders for data which can be loaded on demand
DeclareCategory("IsLoadInfo", IsObject);
DeclareOperation("LoadInfo", [IsFunction, IsList]);
DeclareOperation("Load", [IsLoadInfo]);

##  nodes of data trees
DeclareCategory("IsDataTree", IsObject);
DeclareGlobalFunction("NewDataTree");
DeclareGlobalFunction("AddDataTree");
DeclareGlobalFunction("JoinDataTree");
DeclareGlobalFunction("GetDataTree");
DeclareGlobalFunction("RawDataTree");
DeclareGlobalFunction("AddLoadInfoDataTree");
DeclareGlobalFunction("LeafPathsDataTree");

##  creating an index file for lazy loading of data files
DeclareGlobalFunction("GenerateDataIndexFile");
