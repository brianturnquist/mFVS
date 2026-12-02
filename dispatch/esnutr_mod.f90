!=======================!
!   dispatch : esnutr   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for ESNUTR (SP09 + MOD14). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the program
! or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: ESNUTR_ESTB (AK, CI, EM, IE, KT); ESNUTR_STRP (BC, BM, CA,
! CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS).
! dispatch/esnutr_ext.f90 keeps the legacy external symbols (ESNUTR) for
! callers outside the model.
module ESNUTR_MOD
  implicit none
  private

  public :: ESNUTR, ESNUTR_BIND

  abstract interface
    subroutine ESNUTR_IFACE()
      implicit none
    end subroutine ESNUTR_IFACE
  end interface

  procedure(ESNUTR_IFACE), pointer :: ESNUTR_IMPL => null()

contains

  subroutine ESNUTR_BIND(IMPL)
    procedure(ESNUTR_IFACE) :: IMPL
    ESNUTR_IMPL => IMPL
  end subroutine ESNUTR_BIND

  subroutine ESNUTR()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(ESNUTR_IMPL)) call DISPATCH_UNBOUND('ESNUTR')
    call ESNUTR_IMPL()
  end subroutine ESNUTR

end module ESNUTR_MOD
