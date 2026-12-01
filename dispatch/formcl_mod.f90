!=======================!
!   dispatch : formcl   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for FORMCL (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: FORMCL_BASE (AK, CI, CR, CS, EM, KT, LS, NE, ON, SN, TT,
! UT, WS); FORMCL_FVS_BM (BM); FORMCL_FVS_CA (CA, OC); FORMCL_FVS_EC (EC);
! FORMCL_FVS_PN (OP, PN); FORMCL_FVS_SO (SO); FORMCL_FVS_WC (WC); FORMCL_IE
! (IE); FORMCL_NC (NC). dispatch/formcl_ext.f90 keeps the legacy external
! symbols (FORMCL) for callers outside the model.
module FORMCL_MOD
  implicit none
  private

  public :: FORMCL, FORMCL_BIND

  abstract interface
    subroutine FORMCL_IFACE(ISPC,IFOR,D,FC)
      implicit none
      integer :: ISPC
      integer :: IFOR
      real :: D
      real :: FC
    end subroutine FORMCL_IFACE
  end interface

  procedure(FORMCL_IFACE), pointer :: FORMCL_IMPL => null()

contains

  subroutine FORMCL_BIND(IMPL)
    procedure(FORMCL_IFACE) :: IMPL
    FORMCL_IMPL => IMPL
  end subroutine FORMCL_BIND

  subroutine FORMCL(ISPC,IFOR,D,FC)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ISPC
    integer :: IFOR
    real :: D
    real :: FC
    if (.not.associated(FORMCL_IMPL)) call DISPATCH_UNBOUND('FORMCL')
    call FORMCL_IMPL(ISPC,IFOR,D,FC)
  end subroutine FORMCL

end module FORMCL_MOD
