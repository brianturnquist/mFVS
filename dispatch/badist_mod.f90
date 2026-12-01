!=======================!
!   dispatch : badist   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for BADIST (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: BADIST_CR (CR, EM, IE, TT, UT); BADIST_NE (NE).
! dispatch/badist_ext.f90 keeps the legacy external symbols (BADIST) for
! callers outside the model.
module BADIST_MOD
  implicit none
  private

  public :: BADIST, BADIST_BIND

  abstract interface
    subroutine BADIST_IFACE(DEBUG)
      implicit none
      logical :: DEBUG
    end subroutine BADIST_IFACE
  end interface

  procedure(BADIST_IFACE), pointer :: BADIST_IMPL => null()

contains

  subroutine BADIST_BIND(IMPL)
    procedure(BADIST_IFACE) :: IMPL
    BADIST_IMPL => IMPL
  end subroutine BADIST_BIND

  subroutine BADIST(DEBUG)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    logical :: DEBUG
    if (.not.associated(BADIST_IMPL)) call DISPATCH_UNBOUND('BADIST')
    call BADIST_IMPL(DEBUG)
  end subroutine BADIST

end module BADIST_MOD
