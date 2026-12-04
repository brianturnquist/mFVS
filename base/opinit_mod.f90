!====================================!
!   Initialize activity scheduling   !
!====================================!
! BASE $Id$
! Checked home of OPINIT (MOD13b). Internal callers import it from this module,
! so the compiler checks its arguments; base/opinit.f90 keeps the legacy
! external procedure.
module OPINIT_MOD
  implicit none
  private
  public :: OPINIT

contains

  subroutine OPINIT
    use OPCOM_MOD, only: MAXACT, MAXEVA, MAXPRM, MXTST4, LBSETS, LOPEVN, LTSTV4, ICACT, ICOD, &
         &IEPT, IEVA, IEVT, ILGNUM, IMGL, IMPL, ISEQDN, ITOPRM, ITST5, LENSLS, LENAGL
    implicit none

    !     OPTION PROCESSING ROUTINE - NL CROOKSTON - JUNE 1981 - MOSCOW

    !     OPINIT IS USED TO INITIALIZE OPTION PROCESSING POINTERS.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: I

    ISEQDN = 0
    IMGL = 1
    IMPL = 1
    ITOPRM = MAXPRM
    IEVA = 1
    ICOD = 1
    IEVT = 1
    ICACT = 1
    ILGNUM = 0
    ITST5 = 0
    IEPT = MAXACT
    LOPEVN = .false.
    do I = 1,MXTST4
       LTSTV4(I) = .false.
       10 continue
    end do
    LBSETS = .false.
    do I = 1,MAXEVA
       LENAGL(I) = -1
       20 continue
    end do
    LENSLS = -1
    return
  end subroutine OPINIT

end module OPINIT_MOD
