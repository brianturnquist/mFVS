!=======================!
!   canada/on : dgbnd   !
!=======================!
! CANADA-ON $Id$
! ON implementation of DGBND (MOD12 + SP10), renamed DGBND_ON. The ON BINDIMPL
! routine binds it to the dispatcher in dispatch/dgbnd_mod.f90 when the
! program is loaded; callers use the dispatcher. The bodies are unchanged.
! Some units here use implicit typing, so the module has no IMPLICIT NONE of
! its own; each unit keeps its original typing rules.
module DGBND_ON_MOD
  private
  public :: DGBND_ON

contains

  subroutine DGBND_ON (ISPC,DBH,DDG)

    !  THIS SUBROUTINE IS USED TO INSURE THAT A MAXIMUM VALUE FOR DG
    !  IS NOT EXCEEDED.

    ! ALL SPECIES USE THE SAME BOUNDING FUNCTION.
    ! THIS FUNCTION IS FROM THE WC VARIANT, BUT WITH THE MAXIMUM VALUE
    ! LOWERED FROM 7.92 TO 6.0 (ARBITRARILY)

    if (DBH .gt.150.)DBH = 150.
    DGMAX = 6.0*EXP(-0.03*DBH)
    if (DDG .gt. DGMAX) DDG = DGMAX
    if (DDG .lt.0.0) DDG = 0.0
    return
  end subroutine DGBND_ON

end module DGBND_ON_MOD
