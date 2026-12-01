!=======================!
!   dispatch : grinit   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for GRINIT (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: GRINIT_AK (AK); GRINIT_BC (BC); GRINIT_BM (BM); GRINIT_CA
! (CA); GRINIT_CI (CI); GRINIT_CR (CR); GRINIT_EC (EC); GRINIT_EM (EM);
! GRINIT_IE (IE); GRINIT_KT (KT); GRINIT_LS (CS, LS, NE); GRINIT_NC (NC);
! GRINIT_OC (OC); GRINIT_ON (ON); GRINIT_OP (OP); GRINIT_SN (SN); GRINIT_SO
! (SO); GRINIT_TT (TT); GRINIT_UT (UT); GRINIT_VBASE (PN, WC); GRINIT_WS (WS).
! dispatch/grinit_ext.f90 keeps the legacy external symbols (GRINIT) for
! callers outside the model.
module GRINIT_MOD
  implicit none
  private

  public :: GRINIT, GRINIT_BIND

  abstract interface
    subroutine GRINIT_IFACE()
      implicit none
    end subroutine GRINIT_IFACE
  end interface

  procedure(GRINIT_IFACE), pointer :: GRINIT_IMPL => null()

contains

  subroutine GRINIT_BIND(IMPL)
    procedure(GRINIT_IFACE) :: IMPL
    GRINIT_IMPL => IMPL
  end subroutine GRINIT_BIND

  subroutine GRINIT()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(GRINIT_IMPL)) call DISPATCH_UNBOUND('GRINIT')
    call GRINIT_IMPL()
  end subroutine GRINIT

end module GRINIT_MOD
