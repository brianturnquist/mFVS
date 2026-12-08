!================!
!   rd : rdatv   !
!================!
! RD $Id$
! BC, BM, CI, CR, EC, EM, IE, KT, NC, PN, SO, TT, UT, WC, WS implementation of
! RDATV (SP08 + MOD14), renamed RDATV_RD. Each of these variants' BINDIMPL
! routine binds it to the dispatcher in dispatch/exrd_mod.f90 when the program
! is loaded; callers use the dispatcher. The bodies are unchanged.
module RDATV_RD_MOD
  implicit none
  private
  public :: RDATV_RD

contains

  subroutine RDATV_RD (L,LTREE)
    use RDADD_MOD, only: RRMAN, RRTINV
    implicit none

    !  RETURNS L=TRUE, TO INDICATE THAT ROOT DISEASE MODEL IS AVAILABLE
    !  WITH THE PROGRAM BEING RUN AND IS ACTUALLY BEING CALLED.

    !  CALLED BY :
    !     RDCMPR  [ROOT DISEASE]
    !     RDMN1   [ROOT DISEASE]
    !     RDTDEL  [ROOT DISEASE]
    !     RDTRP   [ROOT DISEASE]
    !     INITRE  [PROGNOSIS]
    !     INTREE  [PROGNOSIS]

    !  CALLS     :
    !     NONE

    !  PARAMETERS :
    !     L     - FLAG THAT IS SET TO TRUE WHEN THE ROOT DISEASE MODEL IS
    !             BEING RUN.
    !     LTREE - FLAG IS TRUE IF MODEL IS BEING INITIALIZED BY THE
    !             INPUT TREELIST.

    ! Common blocks
    include 'PRGPRM.f90'
    include 'RDPARM.f90'

    ! Variables
    logical :: L,LTREE

    L = RRTINV .or. RRMAN
    LTREE = RRTINV

    return
  end subroutine RDATV_RD

end module RDATV_RD_MOD
