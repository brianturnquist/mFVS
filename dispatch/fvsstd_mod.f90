!=======================!
!   dispatch : fvsstd   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for FVSSTD (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: FVSSTD_METRIC (BC, ON); FVSSTD_VBASE (AK, BM, CA, CI, CR,
! CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS).
! dispatch/fvsstd_ext.f90 keeps the legacy external symbols (FVSSTD) for
! callers outside the model.
module FVSSTD_MOD
  implicit none
  private

  public :: FVSSTD, FVSSTD_BIND

  abstract interface
    subroutine FVSSTD_IFACE(IWHO)
      implicit none
      integer :: IWHO
    end subroutine FVSSTD_IFACE
  end interface

  procedure(FVSSTD_IFACE), pointer :: FVSSTD_IMPL => null()

contains

  subroutine FVSSTD_BIND(IMPL)
    procedure(FVSSTD_IFACE) :: IMPL
    FVSSTD_IMPL => IMPL
  end subroutine FVSSTD_BIND

  subroutine FVSSTD(IWHO)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: IWHO
    if (.not.associated(FVSSTD_IMPL)) call DISPATCH_UNBOUND('FVSSTD')
    call FVSSTD_IMPL(IWHO)
  end subroutine FVSSTD

end module FVSSTD_MOD
