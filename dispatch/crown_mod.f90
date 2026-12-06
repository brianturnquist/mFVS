!======================!
!   dispatch : crown   !
!======================!
! DISPATCH $Id$
! Per-variant dispatcher for CROWN, CRCONS (MOD12 + SP10). Callers import the
! names from this module, so the compiler checks their arguments. Each call
! goes to the implementation that the variant table binds at selection.
! Implementations: CROWN_FAMILY (vbase/crown_family_mod.f90) for BM, CA, CS,
! EC, EM, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, UT and WC; CROWN_AK (AK);
! CROWN_BC (BC); CROWN_CI (CI); CROWN_CR (CR); CROWN_IE (IE); CROWN_TT (TT);
! CROWN_WS (WS). dispatch/crown_ext.f90 keeps the legacy external symbols
! (CROWN, CRCONS) for callers outside the model.
module CROWN_MOD
  implicit none
  private

  public :: CROWN, CROWN_BIND, CRCONS, CRCONS_BIND

  public :: CROWN_IFACE
  public :: CRCONS_IFACE

  abstract interface
    subroutine CROWN_IFACE()
      implicit none
    end subroutine CROWN_IFACE
    subroutine CRCONS_IFACE()
      implicit none
    end subroutine CRCONS_IFACE
  end interface

  procedure(CROWN_IFACE), pointer :: CROWN_IMPL => null()
  procedure(CRCONS_IFACE), pointer :: CRCONS_IMPL => null()

contains

  subroutine CROWN_BIND(IMPL)
    procedure(CROWN_IFACE) :: IMPL
    CROWN_IMPL => IMPL
  end subroutine CROWN_BIND

  subroutine CROWN()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(CROWN_IMPL)) call DISPATCH_UNBOUND('CROWN')
    call CROWN_IMPL()
  end subroutine CROWN

  subroutine CRCONS_BIND(IMPL)
    procedure(CRCONS_IFACE) :: IMPL
    CRCONS_IMPL => IMPL
  end subroutine CRCONS_BIND

  subroutine CRCONS()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(CRCONS_IMPL)) call DISPATCH_UNBOUND('CRCONS')
    call CRCONS_IMPL()
  end subroutine CRCONS

end module CROWN_MOD
