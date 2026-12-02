!=======================!
!   dispatch : esuckr   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for ESUCKR (SP09 + MOD14). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the program
! or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: ESUCKR_ESTB (AK, CI, EM, IE, KT); ESUCKR_METRIC (BC, ON);
! ESUCKR_STRP (BM, CA, CR, CS, EC, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC,
! WS). dispatch/esuckr_ext.f90 keeps the legacy external symbols (ESUCKR) for
! callers outside the model.
module ESUCKR_MOD
  implicit none
  private

  public :: ESUCKR, ESUCKR_BIND

  abstract interface
    subroutine ESUCKR_IFACE()
      implicit none
    end subroutine ESUCKR_IFACE
  end interface

  procedure(ESUCKR_IFACE), pointer :: ESUCKR_IMPL => null()

contains

  subroutine ESUCKR_BIND(IMPL)
    procedure(ESUCKR_IFACE) :: IMPL
    ESUCKR_IMPL => IMPL
  end subroutine ESUCKR_BIND

  subroutine ESUCKR()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(ESUCKR_IMPL)) call DISPATCH_UNBOUND('ESUCKR')
    call ESUCKR_IMPL()
  end subroutine ESUCKR

end module ESUCKR_MOD
