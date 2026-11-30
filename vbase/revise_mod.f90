!====================!
!   vbase : revise   !
!====================!
! Checked home of REVISE (MOD10a). Internal callers import it from this
! module, so the compiler checks their arguments; vbase/revise.f90 keeps the
! legacy external procedure.
module REVISE_MOD
  implicit none
  private
  public :: REVISE

contains

  subroutine REVISE(VAR, REV)
    use FVSVERSION
    implicit none

    ! VBASE

    !  REVISE -- Returns the build date for use in run output headers.
    !  CALLED FROM: GROHED, FILOPN, SUMHED, SUMOUT, ECVOLS, PRTRLS, DGDRIV

    ! Variables
    character(len=2) :: VAR
    character(len=10) :: REV

    REV = FVSVER_DATE

    return
  end subroutine REVISE

end module REVISE_MOD
