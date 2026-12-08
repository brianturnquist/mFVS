!===============================!
!   Initialize activity links   !
!===============================!
! BASE $Id$
! Checked home of LNKINT (MOD13b). Internal callers import it from this module,
! so the compiler checks its arguments; base/lnkint.f90 keeps the legacy
! external procedure.
module LNKINT_MOD
  implicit none
  private
  public :: LNKINT

contains

  subroutine LNKINT
    use VARCFG_MOD, only: CFG_MAXSP
    use CONTRL_MOD, only: NUMSP, IBEGIN, IREF, ISCT, KOUNT
    implicit none

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: I

    NUMSP = 0
    do I = 1,CFG_MAXSP
       ISCT(I,1) = 0
       ISCT(I,2) = 0
       IBEGIN(I) = 0
       IREF(I) = 0
       KOUNT(I) = 0
       20 continue
    end do
    return
  end subroutine LNKINT

end module LNKINT_MOD
