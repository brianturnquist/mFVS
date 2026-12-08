!==========================!
!   Link activity chains   !
!==========================!
! BASE $Id$
! Checked home of LNKCHN (MOD13b). Internal callers import it from this module,
! so the compiler checks its arguments; base/lnkchn.f90 keeps the legacy
! external procedure.
module LNKCHN_MOD
  implicit none
  private
  public :: LNKCHN

contains

  subroutine LNKCHN (ITREE)
    use ARRAYS_MOD, only: IND2, ISP
    use PLOT_MOD, only: NSP
    use CONTRL_MOD, only: IUSED, NUMSP, IBEGIN, IREF, KOUNT, KPTR
    implicit none

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: ITREE,II,KPTRII,IR

    II = ISP(ITREE)
    if (IBEGIN(II) .ne. 0) go to 30
    IBEGIN(II) = ITREE
    NUMSP = NUMSP + 1
    IUSED(NUMSP) = NSP(II,1)
    IREF(II) = NUMSP
    go to 40
    30 continue
    KPTRII = KPTR(II)
    IND2(KPTRII) = ITREE
    40 continue
    KPTR(II) = ITREE
    IR = IREF(II)

    !     COUNT NUMBER OF TREE RECORDS PER SPECIES

    KOUNT(IR) = KOUNT(IR) + 1

    return
  end subroutine LNKCHN

end module LNKCHN_MOD
