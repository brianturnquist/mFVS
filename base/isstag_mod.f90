!================================================!
!   Initialize structural stage classification   !
!================================================!
! BASE $Id$
! Checked home of ISSTAG and RQSSTG (MOD13e). Internal callers import them from
! this module, so the compiler checks their arguments; base/isstag.f90 keeps
! the legacy external procedures.
module ISSTAG_MOD
  implicit none
  private
  public :: ISSTAG, RQSSTG

contains

  subroutine ISSTAG
    use SSTGMC_MOD, only: LCALC, LPRNT, IRREF, ISTRCL, CCMIN, GAPPCT, PCTSMX, SAWDBH, SSDBH, &
         &TPAMIN, OSTRST
    implicit none

    !   INITIALIZE THE STAND STRUCTURAL STAGE CLASSES CALCULATIONS.
    !   SEE SUBROUTINE SSTAGE.

    !   N.L.CROOKSTON - INT MOSCOW - JUNE 1996 AND WITH
    !   A.R.STAGE - INT MOSCOW - JUNE 1997

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    logical :: LON,LPRT
    integer :: I,J

    !     INITIALIZE THE STAND STRUCTURAL STAGE ROUTINE.

    ISTRCL = 0
    LCALC = .false.
    LPRNT = .true.
    SSDBH = 5.
    SAWDBH = 25.
    GAPPCT = 30.
    PCTSMX = 30.
    CCMIN = 5.
    TPAMIN = 200.
    IRREF = -1
    do I = 1,33
       do J = 1,2
          OSTRST(I,J) = 0
       end do
    end do
    return

    entry RQSSTG (LON,LPRT)

    !     ENTRY USED TO REQUEST STRUCTURE CLASSIFICATION WITHOUT KEYWORDS

    LCALC = LON
    LPRNT = LPRT

  end subroutine ISSTAG

end module ISSTAG_MOD
