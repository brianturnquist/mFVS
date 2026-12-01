!=======================!
!   dispatch : disply   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for DISPLY (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: DISPLY_METRIC (BC, ON); DISPLY_VBASE (AK, BM, CA, CI, CR,
! CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS).
! dispatch/disply_ext.f90 keeps the legacy external symbols (DISPLY) for
! callers outside the model.
module DISPLY_MOD
  implicit none
  private

  public :: DISPLY, DISPLY_BIND

  abstract interface
    subroutine DISPLY_IFACE()
      implicit none
    end subroutine DISPLY_IFACE
  end interface

  procedure(DISPLY_IFACE), pointer :: DISPLY_IMPL => null()

contains

  subroutine DISPLY_BIND(IMPL)
    procedure(DISPLY_IFACE) :: IMPL
    DISPLY_IMPL => IMPL
  end subroutine DISPLY_BIND

  subroutine DISPLY()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(DISPLY_IMPL)) call DISPATCH_UNBOUND('DISPLY')
    call DISPLY_IMPL()
  end subroutine DISPLY

end module DISPLY_MOD
