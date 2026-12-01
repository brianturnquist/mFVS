!======================!
!   dispatch : morts   !
!======================!
! DISPATCH $Id$
! Per-variant dispatcher for MORTS, MORCON (MOD12 + SP10). Callers import the
! names from this module, so the compiler checks their arguments. Each call
! goes to the implementation that the variant's BINDIMPL routine bound when
! the program or library was loaded (base/blkinit.c runs BLKINIT, which calls
! it). Implementations: MORTS_AK (AK); MORTS_VBASE (BC, BM, CA, CI, CR, CS,
! EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS).
! dispatch/morts_ext.f90 keeps the legacy external symbols (MORTS, MORCON) for
! callers outside the model.
module MORTS_MOD
  implicit none
  private

  public :: MORTS, MORTS_BIND, MORCON, MORCON_BIND

  abstract interface
    subroutine MORTS_IFACE()
      implicit none
    end subroutine MORTS_IFACE
    subroutine MORCON_IFACE()
      implicit none
    end subroutine MORCON_IFACE
  end interface

  procedure(MORTS_IFACE), pointer :: MORTS_IMPL => null()
  procedure(MORCON_IFACE), pointer :: MORCON_IMPL => null()

contains

  subroutine MORTS_BIND(IMPL)
    procedure(MORTS_IFACE) :: IMPL
    MORTS_IMPL => IMPL
  end subroutine MORTS_BIND

  subroutine MORTS()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(MORTS_IMPL)) call DISPATCH_UNBOUND('MORTS')
    call MORTS_IMPL()
  end subroutine MORTS

  subroutine MORCON_BIND(IMPL)
    procedure(MORCON_IFACE) :: IMPL
    MORCON_IMPL => IMPL
  end subroutine MORCON_BIND

  subroutine MORCON()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(MORCON_IMPL)) call DISPATCH_UNBOUND('MORCON')
    call MORCON_IMPL()
  end subroutine MORCON

end module MORTS_MOD
