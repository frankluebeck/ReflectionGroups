############################################################################
##  
#W  InductionBrowse.gi    GAP package ReflectionGroups          Frank Lübeck
##  
##  A Browse method for induction tables (this file is only read if the 
##  Browse package is loaded).
##  

InstallMethod(Browse, "for induction tables", [IsInductionTable],
function(t)
  local head;
  head := Concatenation(t!.what, " from ", ReflectionName(t!.subgroup), 
                        " to ", ReflectionName(t!.group));
  NCurses.BrowseDenseList(InductionMatrix(t), rec(
    header := [head, ""],
    labelsRow := List(CharacterNames(t!.group), a-> [a]),
    labelsCol := [CharacterNames(t!.subgroup)],
    convertEntry := NCurses.ReplaceZeroByDot
  ));
end);
