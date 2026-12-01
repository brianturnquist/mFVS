!=======================!
!   dispatch : sitset   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for SITSET (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: SITSET_AK (AK); SITSET_BC (BC); SITSET_BM (BM); SITSET_CA
! (CA); SITSET_CI (CI); SITSET_CR (CR); SITSET_CS (CS); SITSET_EC (EC);
! SITSET_EM (EM); SITSET_IE (IE); SITSET_KT (KT); SITSET_LS (LS); SITSET_NC
! (NC); SITSET_NE (NE); SITSET_OC (OC); SITSET_ON (ON); SITSET_OP (OP);
! SITSET_PN (PN); SITSET_SN (SN); SITSET_SO (SO); SITSET_TT (TT); SITSET_UT
! (UT); SITSET_WC (WC); SITSET_WS (WS). dispatch/sitset_ext.f90 keeps the
! legacy external symbols (SITSET) for callers outside the model.
module SITSET_MOD
  implicit none
  private

  public :: SITSET, SITSET_BIND

  abstract interface
    subroutine SITSET_IFACE()
      implicit none
    end subroutine SITSET_IFACE
  end interface

  procedure(SITSET_IFACE), pointer :: SITSET_IMPL => null()

contains

  subroutine SITSET_BIND(IMPL)
    procedure(SITSET_IFACE) :: IMPL
    SITSET_IMPL => IMPL
  end subroutine SITSET_BIND

  subroutine SITSET()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(SITSET_IMPL)) call DISPATCH_UNBOUND('SITSET')
    call SITSET_IMPL()
  end subroutine SITSET

end module SITSET_MOD
