!=======================!
!   dispatch : fmcrow   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for FMCROW (SP11 + MOD14). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the program
! or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: FMCROW_AK (AK); FMCROW_BASE (KT, NC); FMCROW_BC (BC);
! FMCROW_BM (BM); FMCROW_CA (CA, OC); FMCROW_CI (CI); FMCROW_CR (CR); FMCROW_EC
! (EC); FMCROW_EM (EM); FMCROW_IE (IE); FMCROW_OP (OP); FMCROW_PN (PN, WC);
! FMCROW_SN (SN); FMCROW_SO (SO); FMCROW_TT (TT); FMCROW_UT (UT); FMCROW_VBASE
! (CS, LS, NE, ON); FMCROW_WS (WS). dispatch/fmcrow_ext.f90 keeps the legacy
! external symbols (FMCROW) for callers outside the model.
module FMCROW_MOD
  implicit none
  private

  public :: FMCROW, FMCROW_BIND

  abstract interface
    subroutine FMCROW_IFACE()
      implicit none
    end subroutine FMCROW_IFACE
  end interface

  procedure(FMCROW_IFACE), pointer :: FMCROW_IMPL => null()

contains

  subroutine FMCROW_BIND(IMPL)
    procedure(FMCROW_IFACE) :: IMPL
    FMCROW_IMPL => IMPL
  end subroutine FMCROW_BIND

  subroutine FMCROW()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(FMCROW_IMPL)) call DISPATCH_UNBOUND('FMCROW')
    call FMCROW_IMPL()
  end subroutine FMCROW

end module FMCROW_MOD
