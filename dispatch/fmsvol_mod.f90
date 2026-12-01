!=======================!
!   dispatch : fmsvol   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for FMSVOL, FMSVL2 (SP11 + MOD14). Callers import the
! names from this module, so the compiler checks their arguments. Each call
! goes to the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: FMSVOL_BASE (AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC,
! NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS); FMSVOL_BC (BC).
! dispatch/fmsvol_ext.f90 keeps the legacy external symbols (FMSVOL, FMSVL2)
! for callers outside the model.
module FMSVOL_MOD
  implicit none
  private

  public :: FMSVOL, FMSVOL_BIND, FMSVL2, FMSVL2_BIND

  abstract interface
    subroutine FMSVOL_IFACE(II,XHT,VOL2HT,DEBUG,IOUT)
      implicit none
      integer :: II
      real :: XHT
      real :: VOL2HT
      logical :: DEBUG
      integer :: IOUT
    end subroutine FMSVOL_IFACE
    subroutine FMSVL2_IFACE(JSP,XD,XH,XHT,VOL2HT,CRWNRTO,LIVEDEAD,LMERCHIN,DEBUG,IOUT)
      implicit none
      integer :: JSP
      real :: XD
      real :: XH
      real :: XHT
      real :: VOL2HT
      integer :: CRWNRTO
      character(len=1) :: LIVEDEAD
      logical :: LMERCHIN
      logical :: DEBUG
      integer :: IOUT
    end subroutine FMSVL2_IFACE
  end interface

  procedure(FMSVOL_IFACE), pointer :: FMSVOL_IMPL => null()
  procedure(FMSVL2_IFACE), pointer :: FMSVL2_IMPL => null()

contains

  subroutine FMSVOL_BIND(IMPL)
    procedure(FMSVOL_IFACE) :: IMPL
    FMSVOL_IMPL => IMPL
  end subroutine FMSVOL_BIND

  subroutine FMSVOL(II,XHT,VOL2HT,DEBUG,IOUT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: II
    real :: XHT
    real :: VOL2HT
    logical :: DEBUG
    integer :: IOUT
    if (.not.associated(FMSVOL_IMPL)) call DISPATCH_UNBOUND('FMSVOL')
    call FMSVOL_IMPL(II,XHT,VOL2HT,DEBUG,IOUT)
  end subroutine FMSVOL

  subroutine FMSVL2_BIND(IMPL)
    procedure(FMSVL2_IFACE) :: IMPL
    FMSVL2_IMPL => IMPL
  end subroutine FMSVL2_BIND

  subroutine FMSVL2(JSP,XD,XH,XHT,VOL2HT,CRWNRTO,LIVEDEAD,LMERCHIN,DEBUG,IOUT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: JSP
    real :: XD
    real :: XH
    real :: XHT
    real :: VOL2HT
    integer :: CRWNRTO
    character(len=1) :: LIVEDEAD
    logical :: LMERCHIN
    logical :: DEBUG
    integer :: IOUT
    if (.not.associated(FMSVL2_IMPL)) call DISPATCH_UNBOUND('FMSVL2')
    call FMSVL2_IMPL(JSP,XD,XH,XHT,VOL2HT,CRWNRTO,LIVEDEAD,LMERCHIN,DEBUG,IOUT)
  end subroutine FMSVL2

end module FMSVOL_MOD
