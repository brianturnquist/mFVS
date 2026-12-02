!===================!
!   strp : esmsgs   !
!===================!
! STRP $Id$
! BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS
! implementation of ESMSGS (SP09 + MOD14), renamed ESMSGS_STRP. Each of these
! variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/esmsgs_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module ESMSGS_STRP_MOD
  implicit none
  private
  public :: ESMSGS_STRP

contains

  subroutine ESMSGS_STRP (JOREGT)
    implicit none

    !     CALLED FROM ESIN TO PRINT HABITAT TYPE GROUPS FOR THE
    !     REGENERATION ESTABLISHMENT MODEL.

    ! Variables
    integer :: JOREGT

    write(JOREGT,100)
    100 format('HABITAT TYPE GROUPS USED IN THE REGENERATION',&
         &' ESTABLISHMENT MODEL',//,'GROUP   HABITAT TYPES',/,&
         &'-----   ',34('-'),/)
    return
  end subroutine ESMSGS_STRP

end module ESMSGS_STRP_MOD
