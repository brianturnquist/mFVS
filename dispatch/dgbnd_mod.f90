!======================!
!   dispatch : dgbnd   !
!======================!
! DISPATCH $Id$
! Per-variant dispatcher for DGBND (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: DGBND_IE (AK, BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS,
! NC, NE, OC, SO, TT, UT); DGBND_ON (ON); DGBND_SN (SN); DGBND_WC (OP, PN,
! WC); DGBND_WS (WS). dispatch/dgbnd_ext.f90 keeps the legacy external symbols
! (DGBND) for callers outside the model.
module DGBND_MOD
  implicit none
  private

  public :: DGBND, DGBND_BIND

  abstract interface
    subroutine DGBND_IFACE(ISPC,DBH,DDG)
      implicit none
      integer :: ISPC
      real :: DBH
      real :: DDG
    end subroutine DGBND_IFACE
  end interface

  procedure(DGBND_IFACE), pointer :: DGBND_IMPL => null()

contains

  subroutine DGBND_BIND(IMPL)
    procedure(DGBND_IFACE) :: IMPL
    DGBND_IMPL => IMPL
  end subroutine DGBND_BIND

  subroutine DGBND(ISPC,DBH,DDG)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ISPC
    real :: DBH
    real :: DDG
    if (.not.associated(DGBND_IMPL)) call DISPATCH_UNBOUND('DGBND')
    call DGBND_IMPL(ISPC,DBH,DDG)
  end subroutine DGBND

end module DGBND_MOD
