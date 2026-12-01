!=======================!
!   dispatch : habtyp   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for HABTYP (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: HABTYP_AK (AK, CS, NE, ON); HABTYP_BC (BC); HABTYP_BM (BM);
! HABTYP_CA (CA, OC); HABTYP_CI (CI); HABTYP_CR (CR); HABTYP_EC (EC);
! HABTYP_EM (EM); HABTYP_IE (IE); HABTYP_KT (KT); HABTYP_LS (LS); HABTYP_NC
! (NC); HABTYP_PN (OP, PN); HABTYP_SN (SN); HABTYP_SO (SO); HABTYP_UT (TT,
! UT); HABTYP_WC (WC); HABTYP_WS (WS). HABTYP's implementations differ only in
! the declared length of a character argument; the dispatcher passes the
! caller's string to whichever is bound. dispatch/habtyp_ext.f90 keeps the
! legacy external symbols (HABTYP) for callers outside the model.
module HABTYP_MOD
  implicit none
  private

  public :: HABTYP, HABTYP_LEN10_BIND, HABTYP_LEN20_BIND

  abstract interface
    subroutine HABTYP_LEN10_IFACE(KARD2,ARRAY2)
      implicit none
      character(len=10) :: KARD2
      real :: ARRAY2
    end subroutine HABTYP_LEN10_IFACE
    subroutine HABTYP_LEN20_IFACE(KARD2,ARRAY2)
      implicit none
      character(len=20) :: KARD2
      real :: ARRAY2
    end subroutine HABTYP_LEN20_IFACE
  end interface

  procedure(HABTYP_LEN10_IFACE), pointer :: HABTYP_LEN10_IMPL => null()
  procedure(HABTYP_LEN20_IFACE), pointer :: HABTYP_LEN20_IMPL => null()

contains

  subroutine HABTYP_LEN10_BIND(IMPL)
    procedure(HABTYP_LEN10_IFACE) :: IMPL
    HABTYP_LEN10_IMPL => IMPL
  end subroutine HABTYP_LEN10_BIND

  subroutine HABTYP_LEN20_BIND(IMPL)
    procedure(HABTYP_LEN20_IFACE) :: IMPL
    HABTYP_LEN20_IMPL => IMPL
  end subroutine HABTYP_LEN20_BIND

  subroutine HABTYP(KARD2,ARRAY2)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    character(len=*) :: KARD2
    real :: ARRAY2
    if (associated(HABTYP_LEN10_IMPL)) then
      call HABTYP_LEN10_IMPL(KARD2,ARRAY2)
    else if (associated(HABTYP_LEN20_IMPL)) then
      call HABTYP_LEN20_IMPL(KARD2,ARRAY2)
    else
      call DISPATCH_UNBOUND('HABTYP')
    end if
  end subroutine HABTYP

end module HABTYP_MOD
