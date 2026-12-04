!=================!
!   rd : rdrani   !
!=================!
! RD $Id$
! Checked home of RDRANI (SP08 + MOD14). Internal callers import it from this
! module, so the compiler checks their arguments; rd/rdrani.f90 keeps the
! legacy external procedure.
module RDRANI_MOD
  implicit none
  private
  public :: RDRANI

contains

  subroutine RDRANI(SSEED)
    use RDRANN_MOD, only: S0, SS
    implicit none

    !  THIS SUBROUTINE INITIALIZES THE RANDOM NUMBER GENERATOR FOR THE
    !  ROOT DISEASE MODEL.

    !  CALLED BY :
    !     RDMN1   [ROOT DISEASE]

    !  CALLS     :
    !     NONE

    !  PARAMETERS :
    !     SSEED - SEED VALUE FOR THE ROOT DISEASE RANDOM NUMBER GENERATOR.

    !  Revision History :
    !   11/06/89 - Last revision date.
    !   09/02/14 Lance R. David (FMSC)
    !     Added implicit none and declared variables.

    !OMMON

    ! Common blocks
    include 'PRGPRM.f90'
    include 'RDPARM.f90'

    ! Variables
    integer :: ISEED
    real    :: SSEED

    ISEED = INT(SSEED)
    if (MOD(ISEED,2) .eq.0) ISEED = ISEED + 1
    SS = FLOAT(ISEED)
    S0 = SS

    return
  end subroutine RDRANI

end module RDRANI_MOD
