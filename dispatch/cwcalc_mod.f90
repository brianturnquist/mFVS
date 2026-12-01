!=======================!
!   dispatch : cwcalc   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for CWCALC (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: CWCALC_LS (CS, LS, NE, ON, SN); CWCALC_VIE (AK, BC, BM, CA,
! CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS).
! dispatch/cwcalc_ext.f90 keeps the legacy external symbols (CWCALC) for
! callers outside the model.
module CWCALC_MOD
  implicit none
  private

  public :: CWCALC, CWCALC_BIND

  abstract interface
    subroutine CWCALC_IFACE(ISPC,P,D,H,CR,IICR,CW,IWHO,JOSTND)
      implicit none
      integer :: ISPC
      real :: P
      real :: D
      real :: H
      real :: CR
      integer :: IICR
      real :: CW
      integer :: IWHO
      integer :: JOSTND
    end subroutine CWCALC_IFACE
  end interface

  procedure(CWCALC_IFACE), pointer :: CWCALC_IMPL => null()

contains

  subroutine CWCALC_BIND(IMPL)
    procedure(CWCALC_IFACE) :: IMPL
    CWCALC_IMPL => IMPL
  end subroutine CWCALC_BIND

  subroutine CWCALC(ISPC,P,D,H,CR,IICR,CW,IWHO,JOSTND)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ISPC
    real :: P
    real :: D
    real :: H
    real :: CR
    integer :: IICR
    real :: CW
    integer :: IWHO
    integer :: JOSTND
    if (.not.associated(CWCALC_IMPL)) call DISPATCH_UNBOUND('CWCALC')
    call CWCALC_IMPL(ISPC,P,D,H,CR,IICR,CW,IWHO,JOSTND)
  end subroutine CWCALC

end module CWCALC_MOD
