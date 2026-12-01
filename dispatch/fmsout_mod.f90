!=======================!
!   dispatch : fmsout   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for FMSOUT (SP11 + MOD14). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the program
! or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: FMSOUT_BASE (AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC,
! NE, OC, OP, PN, SN, SO, TT, UT, WC, WS); FMSOUT_METRIC (BC, ON).
! dispatch/fmsout_ext.f90 keeps the legacy external symbols (FMSOUT) for
! callers outside the model.
module FMSOUT_MOD
  implicit none
  private

  public :: FMSOUT, FMSOUT_BIND

  abstract interface
    subroutine FMSOUT_IFACE(IYR)
      implicit none
      integer :: IYR
    end subroutine FMSOUT_IFACE
  end interface

  procedure(FMSOUT_IFACE), pointer :: FMSOUT_IMPL => null()

contains

  subroutine FMSOUT_BIND(IMPL)
    procedure(FMSOUT_IFACE) :: IMPL
    FMSOUT_IMPL => IMPL
  end subroutine FMSOUT_BIND

  subroutine FMSOUT(IYR)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: IYR
    if (.not.associated(FMSOUT_IMPL)) call DISPATCH_UNBOUND('FMSOUT')
    call FMSOUT_IMPL(IYR)
  end subroutine FMSOUT

end module FMSOUT_MOD
