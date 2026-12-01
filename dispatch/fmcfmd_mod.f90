!=======================!
!   dispatch : fmcfmd   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for FMCFMD (SP11 + MOD14). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the program
! or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: FMCFMD_AK (AK, NE); FMCFMD_BASE (OP, PN, WC); FMCFMD_BM
! (BM); FMCFMD_CA (CA, OC); FMCFMD_CI (CI); FMCFMD_CS (CS, SN); FMCFMD_EC (EC);
! FMCFMD_EM (EM); FMCFMD_IE (BC, IE, KT); FMCFMD_LS (LS, ON); FMCFMD_NC (NC);
! FMCFMD_SO (SO); FMCFMD_VUT (CR, TT, UT); FMCFMD_WS (WS).
! dispatch/fmcfmd_ext.f90 keeps the legacy external symbols (FMCFMD) for
! callers outside the model.
module FMCFMD_MOD
  implicit none
  private

  public :: FMCFMD, FMCFMD_BIND

  abstract interface
    subroutine FMCFMD_IFACE(IYR,FMD)
      implicit none
      integer :: IYR
      integer :: FMD
    end subroutine FMCFMD_IFACE
  end interface

  procedure(FMCFMD_IFACE), pointer :: FMCFMD_IMPL => null()

contains

  subroutine FMCFMD_BIND(IMPL)
    procedure(FMCFMD_IFACE) :: IMPL
    FMCFMD_IMPL => IMPL
  end subroutine FMCFMD_BIND

  subroutine FMCFMD(IYR,FMD)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: IYR
    integer :: FMD
    if (.not.associated(FMCFMD_IMPL)) call DISPATCH_UNBOUND('FMCFMD')
    call FMCFMD_IMPL(IYR,FMD)
  end subroutine FMCFMD

end module FMCFMD_MOD
