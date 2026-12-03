!=================================!
!   Stand visualization: SVHABT   !
!=================================!
! BASE $Id$
! Checked home of SVHABT (MOD13d). Internal callers import it from this module,
! so the compiler checks its arguments; base/svhabt.f90 keeps the legacy
! external procedure.
module SVHABT_MOD
  implicit none
  private
  public :: SVHABT

contains

  subroutine SVHABT(XMOD)
    implicit none

    !     STAND VISUALIZATION GENERATION
    !     J.J.MARCHINEK -- RMRS MOSCOW -- JUNE 1998

    !     USED FOR PROCESSING HABITAT INFORMATION FOR SNAGS

    ! Common blocks
    include 'PRGPRM.f90'
    include 'SVDEAD.f90'

    ! Variables
    real    :: XMOD
    XMOD = 1.

    return
  end subroutine SVHABT

end module SVHABT_MOD
