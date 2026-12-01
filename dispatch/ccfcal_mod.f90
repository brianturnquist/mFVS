!=======================!
!   dispatch : ccfcal   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for CCFCAL (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: CCFCAL_AK (AK); CCFCAL_BC (BC); CCFCAL_BM (BM); CCFCAL_CA
! (CA, OC); CCFCAL_CI (CI); CCFCAL_CR (CR); CCFCAL_EC (EC); CCFCAL_EM (EM);
! CCFCAL_IE (IE); CCFCAL_KT (KT); CCFCAL_LS (CS, LS, NE, ON, SN); CCFCAL_NC
! (NC); CCFCAL_PN (OP, PN); CCFCAL_SO (SO); CCFCAL_TT (TT); CCFCAL_UT (UT);
! CCFCAL_WC (WC); CCFCAL_WS (WS). dispatch/ccfcal_ext.f90 keeps the legacy
! external symbols (CCFCAL) for callers outside the model.
module CCFCAL_MOD
  implicit none
  private

  public :: CCFCAL, CCFCAL_BIND

  abstract interface
    subroutine CCFCAL_IFACE(ISPC,D,H,JCR,P,LTHIN,CCFT,CRWDTH,MODE)
      implicit none
      integer :: ISPC
      real :: D
      real :: H
      integer :: JCR
      real :: P
      logical :: LTHIN
      real :: CCFT
      real :: CRWDTH
      integer :: MODE
    end subroutine CCFCAL_IFACE
  end interface

  procedure(CCFCAL_IFACE), pointer :: CCFCAL_IMPL => null()

contains

  subroutine CCFCAL_BIND(IMPL)
    procedure(CCFCAL_IFACE) :: IMPL
    CCFCAL_IMPL => IMPL
  end subroutine CCFCAL_BIND

  subroutine CCFCAL(ISPC,D,H,JCR,P,LTHIN,CCFT,CRWDTH,MODE)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ISPC
    real :: D
    real :: H
    integer :: JCR
    real :: P
    logical :: LTHIN
    real :: CCFT
    real :: CRWDTH
    integer :: MODE
    if (.not.associated(CCFCAL_IMPL)) call DISPATCH_UNBOUND('CCFCAL')
    call CCFCAL_IMPL(ISPC,D,H,JCR,P,LTHIN,CCFT,CRWDTH,MODE)
  end subroutine CCFCAL

end module CCFCAL_MOD
