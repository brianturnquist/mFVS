!======================!
!   dispatch : bfvol   !
!======================!
! DISPATCH $Id$
! Per-variant dispatcher for BFVOL (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: BFVOL_BM (BM); BFVOL_EM (EM); BFVOL_IE (IE); BFVOL_LS (CS,
! LS, NE, ON, SN); BFVOL_NC (NC); BFVOL_SO (SO); BFVOL_UT (TT, UT);
! BFVOL_VBASE (CI, EC, KT, WS); BFVOL_WC (AK, CA, CR, OC, OP, PN, WC).
! dispatch/bfvol_ext.f90 keeps the legacy external symbols (BFVOL) for callers
! outside the model.
module BFVOL_MOD
  implicit none
  private

  public :: BFVOL, BFVOL_BIND

  abstract interface
    subroutine BFVOL_IFACE(ISPC,D,H,D2H,BBFV,TKILL,LCONE,BARK,VMAX,ITHT,BTKFLG)
      implicit none
      integer :: ISPC
      real :: D
      real :: H
      real :: D2H
      real :: BBFV
      logical :: TKILL
      logical :: LCONE
      real :: BARK
      real :: VMAX
      integer :: ITHT
      logical :: BTKFLG
    end subroutine BFVOL_IFACE
  end interface

  procedure(BFVOL_IFACE), pointer :: BFVOL_IMPL => null()

contains

  subroutine BFVOL_BIND(IMPL)
    procedure(BFVOL_IFACE) :: IMPL
    BFVOL_IMPL => IMPL
  end subroutine BFVOL_BIND

  subroutine BFVOL(ISPC,D,H,D2H,BBFV,TKILL,LCONE,BARK,VMAX,ITHT,BTKFLG)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ISPC
    real :: D
    real :: H
    real :: D2H
    real :: BBFV
    logical :: TKILL
    logical :: LCONE
    real :: BARK
    real :: VMAX
    integer :: ITHT
    logical :: BTKFLG
    if (.not.associated(BFVOL_IMPL)) call DISPATCH_UNBOUND('BFVOL')
    call BFVOL_IMPL(ISPC,D,H,D2H,BBFV,TKILL,LCONE,BARK,VMAX,ITHT,BTKFLG)
  end subroutine BFVOL

end module BFVOL_MOD
