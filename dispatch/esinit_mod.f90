!=======================!
!   dispatch : esinit   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for ESINIT, ESEZCR (SP09 + MOD14). Callers import the
! names from this module, so the compiler checks their arguments. Each call
! goes to the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: ESINIT_CI (CI); ESINIT_ESTB (AK, EM, IE, KT); ESINIT_STRP
! (BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS).
! dispatch/esinit_ext.f90 keeps the legacy external symbols (ESINIT, ESEZCR)
! for callers outside the model.
module ESINIT_MOD
  implicit none
  private

  public :: ESINIT, ESINIT_BIND, ESEZCR, ESEZCR_BIND

  abstract interface
    subroutine ESINIT_IFACE()
      implicit none
    end subroutine ESINIT_IFACE
    subroutine ESEZCR_IFACE(JSTND,LKECHO)
      implicit none
      integer :: JSTND
      logical :: LKECHO
    end subroutine ESEZCR_IFACE
  end interface

  procedure(ESINIT_IFACE), pointer :: ESINIT_IMPL => null()
  procedure(ESEZCR_IFACE), pointer :: ESEZCR_IMPL => null()

contains

  subroutine ESINIT_BIND(IMPL)
    procedure(ESINIT_IFACE) :: IMPL
    ESINIT_IMPL => IMPL
  end subroutine ESINIT_BIND

  subroutine ESINIT()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(ESINIT_IMPL)) call DISPATCH_UNBOUND('ESINIT')
    call ESINIT_IMPL()
  end subroutine ESINIT

  subroutine ESEZCR_BIND(IMPL)
    procedure(ESEZCR_IFACE) :: IMPL
    ESEZCR_IMPL => IMPL
  end subroutine ESEZCR_BIND

  subroutine ESEZCR(JSTND,LKECHO)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: JSTND
    logical :: LKECHO
    if (.not.associated(ESEZCR_IMPL)) call DISPATCH_UNBOUND('ESEZCR')
    call ESEZCR_IMPL(JSTND,LKECHO)
  end subroutine ESEZCR

end module ESINIT_MOD
