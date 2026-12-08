!=======================!
!   dispatch : cutstk   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for AUTSTK and CLSSTK (MOD12 + SP10). Callers import
! the names from this module, so the compiler checks their arguments. Each call
! goes to the implementation that the variant table binds at selection:
! _FAMILY (vbase/cutstk_family_mod.f90) for CS, LS and ON; _CR (CR); _IE (AK,
! BC, BM, CA, CI, EC, EM, IE, KT, NC, OC, OP, PN, SN, SO, TT, UT, WC, WS); _NE
! (NE). No legacy external symbol
! remains: CUTQFA's CLSSTK calls, the last external callers, were corrected for
! bug 78. Bug 99 removed the zero-argument CUTSTK, which nothing called.
module CUTSTK_MOD
  implicit none
  private

  public :: AUTSTK, AUTSTK_BIND, CLSSTK, CLSSTK_BIND

  public :: AUTSTK_IFACE
  public :: CLSSTK_IFACE

  abstract interface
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

  procedure(AUTSTK_IFACE), pointer :: AUTSTK_IMPL => null()
  procedure(CLSSTK_IFACE), pointer :: CLSSTK_IMPL => null()

contains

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
