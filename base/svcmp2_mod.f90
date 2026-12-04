!=================================!
!   Stand visualization: SVCMP2   !
!=================================!
! BASE $Id$
! Checked home of SVCMP2 (MOD13d). Internal callers import it from this module,
! so the compiler checks its arguments; base/svcmp2.f90 keeps the legacy
! external procedure.
module SVCMP2_MOD
  implicit none
  private
  public :: SVCMP2

contains

  subroutine SVCMP2(ITARG,ISOUR)
    use SVS_STATE_MOD, only: JSVOUT
    implicit none

    !     STAND VISUALIZATION GENERATION
    !     N.L.CROOKSTON -- RMRS MOSCOW -- NOVEMBER 1998

    !     REGISTER MOVEMENTS OF TREE RECORDS WITH THE VISUALIZATION DATA

    !     INPUT:
    !     ITARG IS A TARGET LOCATION TO WHICH A TREE WILL BE PLACED
    !     ISOUR IS THE INDEX OF THE TREE BEING MOVED.

    !     CALLED FROM COMPRS AND TREDEL.

    ! Common blocks
    include 'PRGPRM.f90'
    include 'CONTRL.f90'
    include 'WORKCM.f90'

    ! Variables
    integer :: ISOUR,ITARG
    integer :: IWKCM1(MAXTRE)
    equivalence (IWKCM1,WORK1)

    if (JSVOUT.eq.0) return

    IWKCM1(ISOUR) = ITARG
    return
  end subroutine SVCMP2

end module SVCMP2_MOD
