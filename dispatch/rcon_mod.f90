!=====================!
!   dispatch : rcon   !
!=====================!
! DISPATCH $Id$
! Per-variant dispatcher for RCON (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: RCON_EM (EM); RCON_IE (AK, BC, BM, CA, CI, CR, CS, EC, IE,
! KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS).
! dispatch/rcon_ext.f90 keeps the legacy external symbols (RCON) for callers
! outside the model.
module RCON_MOD
  implicit none
  private

  public :: RCON, RCON_BIND

  abstract interface
    subroutine RCON_IFACE()
      implicit none
    end subroutine RCON_IFACE
  end interface

  procedure(RCON_IFACE), pointer :: RCON_IMPL => null()

contains

  subroutine RCON_BIND(IMPL)
    procedure(RCON_IFACE) :: IMPL
    RCON_IMPL => IMPL
  end subroutine RCON_BIND

  subroutine RCON()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(RCON_IMPL)) call DISPATCH_UNBOUND('RCON')
    call RCON_IMPL()
  end subroutine RCON

end module RCON_MOD
