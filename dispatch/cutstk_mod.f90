!=======================!
!   dispatch : cutstk   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for CUTSTK, AUTSTK, CLSSTK (MOD12 + SP10). Callers
! import the names from this module, so the compiler checks their arguments.
! Each call goes to the implementation that the variant's BINDIMPL routine
! bound when the program or library was loaded (base/blkinit.c runs BLKINIT,
! which calls it). Implementations: CUTSTK_CR (CR); CUTSTK_CS (CS); CUTSTK_IE
! (AK, BC, BM, CA, CI, EC, EM, IE, KT, NC, OC, OP, PN, SN, SO, TT, UT, WC,
! WS); CUTSTK_LS (LS); CUTSTK_NE (NE); CUTSTK_ON (ON). dispatch/cutstk_ext.f90
! keeps the legacy external symbols (CUTSTK, AUTSTK, CLSSTK) for callers
! outside the model.
module CUTSTK_MOD
  implicit none
  private

  public :: CUTSTK, CUTSTK_BIND, AUTSTK, AUTSTK_BIND, CLSSTK, CLSSTK_BIND

  abstract interface
    subroutine CUTSTK_IFACE()
      implicit none
    end subroutine CUTSTK_IFACE
    subroutine AUTSTK_IFACE(FSTOCK)
      implicit none
      real :: FSTOCK
    end subroutine AUTSTK_IFACE
    subroutine CLSSTK_IFACE(CSTOCK,JTYP,JSPCUT,DL,DU,HL,HU,JPNUM)
      implicit none
      real :: CSTOCK
      integer :: JTYP
      integer :: JSPCUT
      real :: DL
      real :: DU
      real :: HL
      real :: HU
      integer :: JPNUM
    end subroutine CLSSTK_IFACE
  end interface

  procedure(CUTSTK_IFACE), pointer :: CUTSTK_IMPL => null()
  procedure(AUTSTK_IFACE), pointer :: AUTSTK_IMPL => null()
  procedure(CLSSTK_IFACE), pointer :: CLSSTK_IMPL => null()

contains

  subroutine CUTSTK_BIND(IMPL)
    procedure(CUTSTK_IFACE) :: IMPL
    CUTSTK_IMPL => IMPL
  end subroutine CUTSTK_BIND

  subroutine CUTSTK()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(CUTSTK_IMPL)) call DISPATCH_UNBOUND('CUTSTK')
    call CUTSTK_IMPL()
  end subroutine CUTSTK

  subroutine AUTSTK_BIND(IMPL)
    procedure(AUTSTK_IFACE) :: IMPL
    AUTSTK_IMPL => IMPL
  end subroutine AUTSTK_BIND

  subroutine AUTSTK(FSTOCK)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: FSTOCK
    if (.not.associated(AUTSTK_IMPL)) call DISPATCH_UNBOUND('AUTSTK')
    call AUTSTK_IMPL(FSTOCK)
  end subroutine AUTSTK

  subroutine CLSSTK_BIND(IMPL)
    procedure(CLSSTK_IFACE) :: IMPL
    CLSSTK_IMPL => IMPL
  end subroutine CLSSTK_BIND

  subroutine CLSSTK(CSTOCK,JTYP,JSPCUT,DL,DU,HL,HU,JPNUM)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: CSTOCK
    integer :: JTYP
    integer :: JSPCUT
    real :: DL
    real :: DU
    real :: HL
    real :: HU
    integer :: JPNUM
    if (.not.associated(CLSSTK_IMPL)) call DISPATCH_UNBOUND('CLSSTK')
    call CLSSTK_IMPL(CSTOCK,JTYP,JSPCUT,DL,DU,HL,HU,JPNUM)
  end subroutine CLSSTK

end module CUTSTK_MOD
