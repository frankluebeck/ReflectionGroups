############################################################################
##  
#W  PackageInfo.g        GAP package ReflectionGroups           Frank Lübeck
##  
##  Meta information for the package.

SetPackageInfo( rec(

PackageName := "ReflectionGroups",
Subtitle := "Reflection groups, Coxeter groups and their characters",
License := "GPL-2.0-or-later",
CurrentVersion := function()
  local this, dir, v;
  this := INPUT_FILENAME();
  dir := this{[1..Length(this)-13]};
  v := StringFile(Concatenation(dir, "VERSION"));
  NormalizeWhitespace(v);
  return v;
end,
Version := "0.2.dev",
# dd/mm/yyyy
Date := "04/12/2026",
Persons := [
  rec(
    IsAuthor := true,
    IsMaintainer := true,
    FirstNames := "Frank",
    LastName := "Lübeck",
    WWWHome := "https://www.math.rwth-aachen.de/~Frank.Luebeck",
    Email := "Frank.Luebeck@Math.RWTH-Aachen.De",
    PostalAddress := Concatenation(
               "Frank Lübeck\n",
               "Lehrstuhl für Algebra und Zahlentheorie\n",
               "RWTH Aachen\n",
               "Pontdriesch 14/16\n",
               "52062 Aachen\n",
               "GERMANY" ),
    Place := "Aachen",
    Institution := "Lehrstuhl für Algebra und Zahlentheorie, RWTH Aachen",
  ),
],

SourceRepository := rec(
  Type := "git",
  URL := "https://github.com/frankluebeck/ReflectionGroups.git/"
),
IssueTrackerURL := Concatenation( "https:// ", ~.SourceRepository.URL, "/issues" ),
PackageWWWHome  :=
              "https://www.math.rwth-aachen.de/~Frank.Luebeck/ReflectionGroups/",
PackageInfoURL  := Concatenation( ~.PackageWWWHome, "PackageInfo.g" ),
README_URL      := Concatenation( ~.PackageWWWHome, "README.md" ),
ArchiveURL      := Concatenation( ~.PackageWWWHome, 
                                 "ReflectionGroups-0.2.dev"),
ArchiveFormats := ".tar.gz",
Status := "dev",
AbstractHTML   :=  "",
PackageDoc := rec(
  BookName  := "ReflectionGroups",
  ArchiveURLSubset := ["doc"],
  HTMLStart := "doc/chap0.html",
  PDFFile   := "doc/manual.pdf",
  SixFile   := "doc/manual.six",
  LongTitle := "Reflection groups, Coxeter groups and their characters",
),
Dependencies := rec(
  GAP := ">= 4.16",
  NeededOtherPackages := [ [ "GAPDoc", ">= 1.6" ], [ "CTblLib", ">= 1.3" ],
                           [ "CCTab", ">= 0.3" ] ],
  SuggestedOtherPackages := [ [ "Browse", ">= 1.8" ] ],
  ExternalConditions := [ ],
),
AvailabilityTest := ReturnTrue,
TestFile := "tst/testall.g",
Keywords := [ "reflection group", "Coxeter group", "root system",
              "Iwahori-Hecke algebra", "CHEVIE" ],
));
