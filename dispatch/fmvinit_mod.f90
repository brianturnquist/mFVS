!========================!
!   dispatch : fmvinit   !
!========================!
! DISPATCH $Id$
! Per-variant dispatcher for FMVINIT (SP11 + MOD14). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the program
! or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: FMVINIT_AK (AK); FMVINIT_BASE (OP, PN, WC); FMVINIT_BC (BC);
! FMVINIT_BM (BM); FMVINIT_CA (CA, OC); FMVINIT_CI (CI); FMVINIT_CR (CR);
! FMVINIT_CS (CS); FMVINIT_EC (EC); FMVINIT_EM (EM); FMVINIT_IE (IE);
! FMVINIT_KT (KT); FMVINIT_LS (LS, ON); FMVINIT_NC (NC); FMVINIT_NE (NE);
! FMVINIT_SN (SN); FMVINIT_SO (SO); FMVINIT_TT (TT); FMVINIT_UT (UT);
! FMVINIT_WS (WS). dispatch/fmvinit_ext.f90 keeps the legacy external symbols
! (FMVINIT) for callers outside the model.
module FMVINIT_MOD
  implicit none
  private

  public :: FMVINIT, FMVINIT_BIND

  abstract interface
    subroutine FMVINIT_IFACE()
      implicit none
    end subroutine FMVINIT_IFACE
  end interface

  procedure(FMVINIT_IFACE), pointer :: FMVINIT_IMPL => null()

contains

  subroutine FMVINIT_BIND(IMPL)
    procedure(FMVINIT_IFACE) :: IMPL
    FMVINIT_IMPL => IMPL
  end subroutine FMVINIT_BIND

  subroutine FMVINIT()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(FMVINIT_IMPL)) call DISPATCH_UNBOUND('FMVINIT')
    call FMVINIT_IMPL()
  end subroutine FMVINIT

end module FMVINIT_MOD
