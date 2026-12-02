!=======================!
!   dispatch : esmsgs   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for ESMSGS (SP09 + MOD14). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the program
! or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: ESMSGS_ESTB (AK, CI, EM, IE, KT); ESMSGS_STRP (BC, BM, CA,
! CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS).
! dispatch/esmsgs_ext.f90 keeps the legacy external symbols (ESMSGS) for
! callers outside the model.
module ESMSGS_MOD
  implicit none
  private

  public :: ESMSGS, ESMSGS_BIND

  abstract interface
    subroutine ESMSGS_IFACE(JOREGT)
      implicit none
      integer :: JOREGT
    end subroutine ESMSGS_IFACE
  end interface

  procedure(ESMSGS_IFACE), pointer :: ESMSGS_IMPL => null()

contains

  subroutine ESMSGS_BIND(IMPL)
    procedure(ESMSGS_IFACE) :: IMPL
    ESMSGS_IMPL => IMPL
  end subroutine ESMSGS_BIND

  subroutine ESMSGS(JOREGT)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: JOREGT
    if (.not.associated(ESMSGS_IMPL)) call DISPATCH_UNBOUND('ESMSGS')
    call ESMSGS_IMPL(JOREGT)
  end subroutine ESMSGS

end module ESMSGS_MOD
