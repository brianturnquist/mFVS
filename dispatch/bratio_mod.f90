!=======================!
!   dispatch : bratio   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for BRATIO (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: BRATIO_AK (AK); BRATIO_BM (BM); BRATIO_CA (CA, OC);
! BRATIO_CI (CI); BRATIO_CR (CR); BRATIO_EC (EC); BRATIO_KT (CS, KT, NE);
! BRATIO_LS (LS); BRATIO_NC (NC); BRATIO_ON (ON); BRATIO_PN (OP, PN);
! BRATIO_SN (SN); BRATIO_SO (SO); BRATIO_TT (TT); BRATIO_UT (UT); BRATIO_VBASE
! (BC, EM, IE); BRATIO_WC (WC); BRATIO_WS (WS). dispatch/bratio_ext.f90 keeps
! the legacy external symbols (BRATIO) for callers outside the model.
module BRATIO_MOD
  implicit none
  private

  public :: BRATIO, BRATIO_BIND

  abstract interface
    function BRATIO_IFACE(IS,D,H)
      implicit none
      integer :: IS
      real :: D
      real :: H
      real :: BRATIO_IFACE
    end function BRATIO_IFACE
  end interface

  procedure(BRATIO_IFACE), pointer :: BRATIO_IMPL => null()

contains

  subroutine BRATIO_BIND(IMPL)
    procedure(BRATIO_IFACE) :: IMPL
    BRATIO_IMPL => IMPL
  end subroutine BRATIO_BIND

  function BRATIO(IS,D,H)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: IS
    real :: D
    real :: H
    real :: BRATIO
    if (.not.associated(BRATIO_IMPL)) call DISPATCH_UNBOUND('BRATIO')
    BRATIO = BRATIO_IMPL(IS,D,H)
  end function BRATIO

end module BRATIO_MOD
