!=======================!
!   dispatch : cftopk   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for CFTOPK (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: CFTOPK_IE (AK, BC, BM, CA, CI, CR, CS, EC, EM, IE, LS, NC,
! NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS); CFTOPK_KT (KT).
! dispatch/cftopk_ext.f90 keeps the legacy external symbols (CFTOPK) for
! callers outside the model.
module CFTOPK_MOD
  implicit none
  private

  public :: CFTOPK, CFTOPK_BIND

  abstract interface
    subroutine CFTOPK_IFACE(ISPC,D,H,TCF,MCF,SCF,VMAX,LCONE,BARK,ITHT)
      implicit none
      integer :: ISPC
      real :: D
      real :: H
      real :: TCF
      real :: MCF
      real :: SCF
      real :: VMAX
      logical :: LCONE
      real :: BARK
      integer :: ITHT
    end subroutine CFTOPK_IFACE
  end interface

  procedure(CFTOPK_IFACE), pointer :: CFTOPK_IMPL => null()

contains

  subroutine CFTOPK_BIND(IMPL)
    procedure(CFTOPK_IFACE) :: IMPL
    CFTOPK_IMPL => IMPL
  end subroutine CFTOPK_BIND

  subroutine CFTOPK(ISPC,D,H,TCF,MCF,SCF,VMAX,LCONE,BARK,ITHT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ISPC
    real :: D
    real :: H
    real :: TCF
    real :: MCF
    real :: SCF
    real :: VMAX
    logical :: LCONE
    real :: BARK
    integer :: ITHT
    if (.not.associated(CFTOPK_IMPL)) call DISPATCH_UNBOUND('CFTOPK')
    call CFTOPK_IMPL(ISPC,D,H,TCF,MCF,SCF,VMAX,LCONE,BARK,ITHT)
  end subroutine CFTOPK

end module CFTOPK_MOD
