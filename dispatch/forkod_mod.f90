!=======================!
!   dispatch : forkod   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for FORKOD (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: FORKOD_AK (AK); FORKOD_BC (BC); FORKOD_BM (BM); FORKOD_CA
! (CA, OC); FORKOD_CI (CI); FORKOD_CR (CR); FORKOD_CS (CS); FORKOD_EC (EC);
! FORKOD_EM (EM); FORKOD_IE (IE); FORKOD_KT (KT); FORKOD_LS (LS); FORKOD_NC
! (NC); FORKOD_NE (NE); FORKOD_ON (ON); FORKOD_PN (OP, PN); FORKOD_SN (SN);
! FORKOD_SO (SO); FORKOD_TT (TT); FORKOD_UT (UT); FORKOD_WC (WC); FORKOD_WS
! (WS). dispatch/forkod_ext.f90 keeps the legacy external symbols (FORKOD) for
! callers outside the model.
module FORKOD_MOD
  implicit none
  private

  public :: FORKOD, FORKOD_BIND

  abstract interface
    subroutine FORKOD_IFACE()
      implicit none
    end subroutine FORKOD_IFACE
  end interface

  procedure(FORKOD_IFACE), pointer :: FORKOD_IMPL => null()

contains

  subroutine FORKOD_BIND(IMPL)
    procedure(FORKOD_IFACE) :: IMPL
    FORKOD_IMPL => IMPL
  end subroutine FORKOD_BIND

  subroutine FORKOD()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(FORKOD_IMPL)) call DISPATCH_UNBOUND('FORKOD')
    call FORKOD_IMPL()
  end subroutine FORKOD

end module FORKOD_MOD
