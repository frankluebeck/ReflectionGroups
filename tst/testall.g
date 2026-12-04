############################################################################
##  
#W  testall.g            GAP package ReflectionGroups           Frank Lübeck
##  
##  Run all .tst files in the tst/ directory.

LoadPackage( "ReflectionGroups" );

TestDirectory(DirectoriesPackageLibrary( "ReflectionGroups", "tst" ), 
              rec(exitGAP := true));
