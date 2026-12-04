!=========================!
!   Decode slope ratios   !
!=========================!
! BASE $Id$
! Checked home of TRNSLO (MOD13c). Internal callers import it from this module,
! so the compiler checks its arguments; base/trnslo.f90 keeps the legacy
! external procedure.
module TRNSLO_MOD
  implicit none
  private
  public :: TRNSLO

contains

  subroutine TRNSLO
    use PLOT_MOD, only: SLOPE
    implicit none

    !  TRNSLO DECODES THE INPUT SLOPE VALUE TO A RATIO.

    ! Common blocks
    include 'PRGPRM.f90'

    !     CONVERT SLOPE TO A RATIO.

    SLOPE = SLOPE/100.
    if (SLOPE.lt.0.0) SLOPE = 0.0
    return
  end subroutine TRNSLO

end module TRNSLO_MOD
