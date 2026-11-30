// Offsets of the rxode2 struct fields that packages linking to rxode2 read
// directly instead of through the pointer table (rxode2ptr.h).  A package
// built against an older rxode2.h reads these fields at the offsets it was
// compiled with, so inserting or removing a field before one of them breaks
// that package until it is rebuilt: new storage goes at the end of the struct.
//
// Pinned: the fields that the CRAN releases of the packages linking to rxode2
// read.  nlmixr2est 7.2.1 reads rx_solve's subjects and ndiff and
// rx_solving_options' cores (and writes ndiff and cores), as does its
// development version; babelmixr2 0.1.12, monolix2rx 0.0.7 and nonmem2rx
// 0.1.12 read none (the last two include only rxode2parseSbuf.h).  A field
// that one of them, or a new package linking to rxode2, starts reading gets
// its assertion here.  The values are the offsets in rxode2 5.1.8, the
// release those packages were built against, which are unchanged since.
// Every field before them is an int, double, bool, char array, fixed-width
// integer, struct of those or pointer, so the layout is the same on every
// 64-bit platform R supports; a 32-bit build is not checked.
#include <stddef.h>
#include <stdint.h>
#include <stdbool.h>
#include <R.h>
#include <Rinternals.h>
#include "../inst/include/rxode2parseStruct.h"

#if UINTPTR_MAX == UINT64_MAX
_Static_assert(offsetof(rx_solve, subjects) == 0,
               "rx_solve.subjects moved; packages linking to rxode2 read it at offset 0: "
               "add new rx_solve storage at the end of the struct");
_Static_assert(offsetof(rx_solve, ndiff) == 2352,
               "rx_solve.ndiff moved; packages linking to rxode2 read it at offset 2352: "
               "add new rx_solve storage at the end of the struct");
_Static_assert(offsetof(rx_solving_options, cores) == 1136,
               "rx_solving_options.cores moved; packages linking to rxode2 read it at offset 1136: "
               "add new rx_solving_options storage at the end of the struct");
#endif
