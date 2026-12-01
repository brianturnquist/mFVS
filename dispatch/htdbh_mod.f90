!======================!
!   dispatch : htdbh   !
!======================!
! DISPATCH $Id$
! Per-variant dispatcher for HTDBH (SP08 + MOD14). Callers import the name from
! this module, so the compiler checks their arguments. Each call goes to the
! implementation that the variant's BINDIMPL routine bound when the program or
! library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations by suffix: _BM (BM); _CA (CA, OC); _CS (CS); _EC (EC); _NC
! (NC); _NE (NE); _PN (AK, OP, PN); _SN (SN); _SO (SO); _LS (LS, ON); _WC (WC);
! _WS (WS); the stubs (BC, CI, CR, EM, IE, TT, UT). dispatch/htdbh_ext.f90
! keeps the legacy external symbol for callers outside the model.
module HTDBH_MOD
  implicit none
  private

  public :: HTDBH, HTDBH_BIND

  abstract interface
    subroutine HTDBH_IFACE(IFOR,ISPC,D,H,MODE)
      implicit none
      integer :: IFOR
      integer :: ISPC
      real :: D
      real :: H
      integer :: MODE
    end subroutine HTDBH_IFACE
  end interface

  procedure(HTDBH_IFACE), pointer :: HTDBH_IMPL => null()

contains

  subroutine HTDBH_BIND(IMPL)
    procedure(HTDBH_IFACE) :: IMPL
    HTDBH_IMPL => IMPL
  end subroutine HTDBH_BIND

  subroutine HTDBH(IFOR,ISPC,D,H,MODE)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: IFOR
    integer :: ISPC
    real :: D
    real :: H
    integer :: MODE
    if (.not.associated(HTDBH_IMPL)) call DISPATCH_UNBOUND('HTDBH')
    call HTDBH_IMPL(IFOR,ISPC,D,H,MODE)
  end subroutine HTDBH

end module HTDBH_MOD
