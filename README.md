ReflectionGroups: a GAP 4 package for reflection groups
=======================================================

This package provides functionality for reflection groups, in 
particular Coxeter groups, root systems and Coxeter
cosets, their conjugacy classes and characters, and character tables of
Iwahori-Hecke algebras. 

This is a port to GAP 4 of parts of the functionality and data from the 

    CHEVIE package for GAP 3 

by Meinolf Geck, Gerhard Hiß, Frank Lübeck, Gunter Malle, Jean Michel
and Götz Pfeiffer.

Much of the background is explained in the articles

    Geck,  M.,  Hiss,  G.,  Lübeck,  F.,  Malle,  G. and Pfeiffer, G.,
    CHEVIE-A  system  for  computing and processing generic character tables
    for finite groups of Lie type, AAECC, 7 (1996), 175–210.

    Michel,  J., The development version of the CHEVIE package of GAP3,
    J. Algebra, 435 (2015), 308–336.
    
Note that the CHEVIE package, in particular the version by Jean Michel
has more functionality. 

This package is meant as a basis for further GAP 4 packages, e.g., on reductive
groups and their representations. 
These other packages may also port more functionality from CHEVIE in GAP 3.

Building the documentation and the tests from the manual examples:

    gap makedoc.g

Running the tests:

    gap tst/testall.g

This package can be distributed under the terms and conditions of the GNU
Public License Version 2 or later, see https://www.gnu.org/licenses or the
file COPYING contained in this package.

   Frank Lübeck


