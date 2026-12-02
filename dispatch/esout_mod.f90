!======================!
!   dispatch : esout   !
!======================!
! DISPATCH $Id$
! Per-variant dispatcher for ESOUT (SP09 + MOD14). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the program
! or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: ESOUT_ESTB (AK, CI, EM, IE, KT); ESOUT_STRP (BC, BM, CA, CR,
! CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS).
! dispatch/esout_ext.f90 keeps the legacy external symbols (ESOUT) for callers
! outside the model.
module ESOUT_MOD
  implicit none
  private

  public :: ESOUT, ESOUT_BIND

  abstract interface
    subroutine ESOUT_IFACE(LFG)
      implicit none
      logical :: LFG
    end subroutine ESOUT_IFACE
  end interface

  procedure(ESOUT_IFACE), pointer :: ESOUT_IMPL => null()

contains

  subroutine ESOUT_BIND(IMPL)
    procedure(ESOUT_IFACE) :: IMPL
    ESOUT_IMPL => IMPL
  end subroutine ESOUT_BIND

  subroutine ESOUT(LFG)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    logical :: LFG
    if (.not.associated(ESOUT_IMPL)) call DISPATCH_UNBOUND('ESOUT')
    call ESOUT_IMPL(LFG)
  end subroutine ESOUT

end module ESOUT_MOD
