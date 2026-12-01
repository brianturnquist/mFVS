!=====================!
!   dispatch : dunn   !
!=====================!
! DISPATCH $Id$
! Per-variant dispatcher for DUNN, GETDUNN (MOD12 + SP10). Callers import the
! names from this module, so the compiler checks their arguments. Each call
! goes to the implementation that the variant's BINDIMPL routine bound when
! the program or library was loaded (base/blkinit.c runs BLKINIT, which calls
! it). Implementations: DUNN_IE (AK, BC, BM, CI, CR, CS, EC, EM, IE, KT, LS,
! NE, OP, PN, SN, TT, UT, WC); DUNN_ON (ON); DUNN_SO (SO); DUNN_VBASE (CA, NC,
! OC); DUNN_WS (WS). dispatch/dunn_ext.f90 keeps the legacy external symbols
! (DUNN, GETDUNN) for callers outside the model.
module DUNN_MOD
  implicit none
  private

  public :: DUNN, DUNN_BIND, GETDUNN, GETDUNN_BIND

  abstract interface
    subroutine DUNN_IFACE(SS)
      implicit none
      real :: SS
    end subroutine DUNN_IFACE
    subroutine GETDUNN_IFACE(XST2)
      implicit none
      real :: XST2(8)
    end subroutine GETDUNN_IFACE
  end interface

  procedure(DUNN_IFACE), pointer :: DUNN_IMPL => null()
  procedure(GETDUNN_IFACE), pointer :: GETDUNN_IMPL => null()

contains

  subroutine DUNN_BIND(IMPL)
    procedure(DUNN_IFACE) :: IMPL
    DUNN_IMPL => IMPL
  end subroutine DUNN_BIND

  subroutine DUNN(SS)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: SS
    if (.not.associated(DUNN_IMPL)) call DISPATCH_UNBOUND('DUNN')
    call DUNN_IMPL(SS)
  end subroutine DUNN

  subroutine GETDUNN_BIND(IMPL)
    procedure(GETDUNN_IFACE) :: IMPL
    GETDUNN_IMPL => IMPL
  end subroutine GETDUNN_BIND

  subroutine GETDUNN(XST2)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    real :: XST2(8)
    if (.not.associated(GETDUNN_IMPL)) call DISPATCH_UNBOUND('GETDUNN')
    call GETDUNN_IMPL(XST2)
  end subroutine GETDUNN

end module DUNN_MOD
