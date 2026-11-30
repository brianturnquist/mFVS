/*
  base : blkinit (SP07)

  Run the variant's former BLOCK DATA initializers when the program or the
  shared library is loaded.

  SP07 turned the per-variant BLOCK DATA units (BLKDAT, CUBRDS, FMCBLK,
  RDBLK1, ESBLKD) into ordinary routines. BLOCK DATA values were in place as
  soon as an FVS program or library was loaded, before any entry point ran,
  and any exported routine may be the first one a caller uses. This
  constructor therefore calls the variant's BLKINIT (bound to the name
  fvsBlockDataInit, in the variant's blkdat.f90) at that same moment, once
  per process. Nothing calls it again per stand.

  The constructor is in the same program or library as the Fortran routines
  it initializes (the CMake recipe keeps this file in the variant's Fortran
  library), so they are loaded together. It only assigns values; it needs
  nothing from the Fortran runtime's own start-up.
*/

void fvsBlockDataInit(void);

#if defined(__GNUC__) || defined(__clang__)
__attribute__((constructor)) static void fvsBlockDataInitAtLoad(void)
{
  fvsBlockDataInit();
}
#else
#error "base/blkinit.c needs a load-time constructor for this C compiler (see SP07)"
#endif
