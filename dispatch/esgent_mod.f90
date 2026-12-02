!=======================!
!   dispatch : esgent   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for ESGENT (SP09 + MOD14). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the program
! or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: ESGENT_AK (AK); ESGENT_ESTB (CI, EM, IE, KT); ESGENT_STRP
! (BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS).
! dispatch/esgent_ext.f90 keeps the legacy external symbols (ESGENT) for
! callers outside the model.
module ESGENT_MOD
  implicit none
  private

  public :: ESGENT, ESGENT_BIND

  abstract interface
    subroutine ESGENT_IFACE(ITRNIN)
      implicit none
      integer :: ITRNIN
    end subroutine ESGENT_IFACE
  end interface

  procedure(ESGENT_IFACE), pointer :: ESGENT_IMPL => null()

contains

  subroutine ESGENT_BIND(IMPL)
    procedure(ESGENT_IFACE) :: IMPL
    ESGENT_IMPL => IMPL
  end subroutine ESGENT_BIND

  subroutine ESGENT(ITRNIN)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ITRNIN
    if (.not.associated(ESGENT_IMPL)) call DISPATCH_UNBOUND('ESGENT')
    call ESGENT_IMPL(ITRNIN)
  end subroutine ESGENT

end module ESGENT_MOD
