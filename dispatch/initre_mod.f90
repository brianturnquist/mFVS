!=======================!
!   dispatch : initre   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for INITRE (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: INITRE_BC (BC); INITRE_ON (ON); INITRE_VBASE (AK, BM, CA,
! CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS).
! dispatch/initre_ext.f90 keeps the legacy external symbols (INITRE) for
! callers outside the model.
module INITRE_MOD
  implicit none
  private

  public :: INITRE, INITRE_BIND

  abstract interface
    subroutine INITRE_IFACE()
      implicit none
    end subroutine INITRE_IFACE
  end interface

  procedure(INITRE_IFACE), pointer :: INITRE_IMPL => null()

contains

  subroutine INITRE_BIND(IMPL)
    procedure(INITRE_IFACE) :: IMPL
    INITRE_IMPL => IMPL
  end subroutine INITRE_BIND

  subroutine INITRE()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(INITRE_IMPL)) call DISPATCH_UNBOUND('INITRE')
    call INITRE_IMPL()
  end subroutine INITRE

end module INITRE_MOD
