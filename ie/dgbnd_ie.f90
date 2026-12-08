!================!
!   ie : dgbnd   !
!================!
! IE $Id$
! AK, BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, SO, TT, UT
! implementation of DGBND (MOD12 + SP10), renamed DGBND_IE. Each of these
! variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/dgbnd_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module DGBND_IE_MOD
  implicit none
  private
  public :: DGBND_IE

contains

  subroutine DGBND_IE (ISPC,DBH,DDG)
    use CONTRL_MOD, only: SIZCAP
    implicit none

    !  THIS SUBROUTINE IS INSURES THAT A MAXIMUM VALUE FOR DIAMETER
    !  GROWTH IS NOT EXCEEDED.

    ! Common blocks
    include 'PRGPRM.f90'

    ! CHECK FOR SIZE CAP COMPLIANCE.
    ! Variables
    integer :: ISPC
    real    :: DDG,DBH

    if ((DBH+DDG).gt.SIZCAP(ISPC,1) .and. SIZCAP(ISPC,3).lt.1.5) then
       DDG = SIZCAP(ISPC,1)-DBH
       if (DDG .lt.0.01) DDG = 0.01
    end if

    return
  end subroutine DGBND_IE

end module DGBND_IE_MOD
