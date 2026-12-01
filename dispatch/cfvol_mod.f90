!======================!
!   dispatch : cfvol   !
!======================!
! DISPATCH $Id$
! Per-variant dispatcher for CFVOL (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: CFVOL_BC (BC); CFVOL_IE (AK, BM, CA, CI, CR, EC, EM, IE,
! NC, OC, OP, PN, SO, TT, UT, WC, WS); CFVOL_KT (KT); CFVOL_LS (CS, LS, NE,
! ON, SN). dispatch/cfvol_ext.f90 keeps the legacy external symbols (CFVOL)
! for callers outside the model.
module CFVOL_MOD
  implicit none
  private

  public :: CFVOL, CFVOL_BIND

  abstract interface
    subroutine CFVOL_IFACE(ISPC,D,H,D2H,VN,VM,VMAX,TKILL,LCONE,BARK,ITHT,CTKFLG)
      implicit none
      integer :: ISPC
      real :: D
      real :: H
      real :: D2H
      real :: VN
      real :: VM
      real :: VMAX
      logical :: TKILL
      logical :: LCONE
      real :: BARK
      integer :: ITHT
      logical :: CTKFLG
    end subroutine CFVOL_IFACE
  end interface

  procedure(CFVOL_IFACE), pointer :: CFVOL_IMPL => null()

contains

  subroutine CFVOL_BIND(IMPL)
    procedure(CFVOL_IFACE) :: IMPL
    CFVOL_IMPL => IMPL
  end subroutine CFVOL_BIND

  subroutine CFVOL(ISPC,D,H,D2H,VN,VM,VMAX,TKILL,LCONE,BARK,ITHT,CTKFLG)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ISPC
    real :: D
    real :: H
    real :: D2H
    real :: VN
    real :: VM
    real :: VMAX
    logical :: TKILL
    logical :: LCONE
    real :: BARK
    integer :: ITHT
    logical :: CTKFLG
    if (.not.associated(CFVOL_IMPL)) call DISPATCH_UNBOUND('CFVOL')
    call CFVOL_IMPL(ISPC,D,H,D2H,VN,VM,VMAX,TKILL,LCONE,BARK,ITHT,CTKFLG)
  end subroutine CFVOL

end module CFVOL_MOD
