!=======================!
!   dispatch : findag   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for FINDAG (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: FINDAG_AK (AK); FINDAG_BM (BM); FINDAG_CA (CA, OC);
! FINDAG_CI (CI); FINDAG_CR (CR); FINDAG_CS (CS, LS); FINDAG_EC (EC);
! FINDAG_EM (EM); FINDAG_IE (BC, IE); FINDAG_KT (KT); FINDAG_NC (NC);
! FINDAG_NE (NE); FINDAG_ON (ON); FINDAG_SN (SN); FINDAG_SO (SO); FINDAG_TT
! (TT); FINDAG_UT (UT); FINDAG_WC (OP, PN, WC); FINDAG_WS (WS).
! dispatch/findag_ext.f90 keeps the legacy external symbols (FINDAG) for
! callers outside the model.
module FINDAG_MOD
  implicit none
  private

  public :: FINDAG, FINDAG_BIND

  abstract interface
    subroutine FINDAG_IFACE(I,ISPC,D1,D2,H,SITAGE,SITHT,AGMAX1,HTMAX1,HTMAX2,DEBUG)
      implicit none
      integer :: I
      integer :: ISPC
      real :: D1
      real :: D2
      real :: H
      real :: SITAGE
      real :: SITHT
      real :: AGMAX1
      real :: HTMAX1
      real :: HTMAX2
      logical :: DEBUG
    end subroutine FINDAG_IFACE
  end interface

  procedure(FINDAG_IFACE), pointer :: FINDAG_IMPL => null()

contains

  subroutine FINDAG_BIND(IMPL)
    procedure(FINDAG_IFACE) :: IMPL
    FINDAG_IMPL => IMPL
  end subroutine FINDAG_BIND

  subroutine FINDAG(I,ISPC,D1,D2,H,SITAGE,SITHT,AGMAX1,HTMAX1,HTMAX2,DEBUG)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: I
    integer :: ISPC
    real :: D1
    real :: D2
    real :: H
    real :: SITAGE
    real :: SITHT
    real :: AGMAX1
    real :: HTMAX1
    real :: HTMAX2
    logical :: DEBUG
    if (.not.associated(FINDAG_IMPL)) call DISPATCH_UNBOUND('FINDAG')
    call FINDAG_IMPL(I,ISPC,D1,D2,H,SITAGE,SITHT,AGMAX1,HTMAX1,HTMAX2,DEBUG)
  end subroutine FINDAG

end module FINDAG_MOD
