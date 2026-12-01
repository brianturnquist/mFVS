!=====================!
!   mistoe : misact   !
!=====================!
! MISTOE $Id$
! AK, BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS
! implementation of MISACT (SP08 + MOD14), renamed MISACT_MISTOE. Each of these
! variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/exmist_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module MISACT_MISTOE_MOD
  implicit none
  private
  public :: MISACT_MISTOE

contains

  subroutine MISACT_MISTOE (LACTV)

    !  Purpose:
    !     Returns TRUE when called to signal that the "real" mistletoe
    !  submodel is linked to the program.  There is an entry in EXMIST
    !  that always returns FALSE.

    implicit none

    ! Variables
    logical :: LACTV
    LACTV = .true.

    return
  end subroutine MISACT_MISTOE

end module MISACT_MISTOE_MOD
