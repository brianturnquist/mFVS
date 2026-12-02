!=====================!
!   dispatch : esin   !
!=====================!
! DISPATCH $Id$
! Per-variant dispatcher for ESIN, ESNOAU, ESKEY (SP09 + MOD14). Callers import
! the names from this module, so the compiler checks their arguments. Each call
! goes to the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: ESIN_ESTB (AK, CI, EM, IE, KT); ESIN_STRP (BC, BM, CA, CR,
! CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS).
! dispatch/esin_ext.f90 keeps the legacy external symbols (ESIN, ESNOAU, ESKEY)
! for callers outside the model.
module ESIN_MOD
  implicit none
  private

  public :: ESIN, ESIN_BIND, ESNOAU, ESNOAU_BIND, ESKEY, ESKEY_BIND

  abstract interface
    subroutine ESIN_IFACE(PASKEY,ARRAY,LNOTBK,KARD,LKECHO)
      implicit none
      character(len=8) :: PASKEY
      real :: ARRAY(12)
      logical :: LNOTBK(12)
      character(len=10) :: KARD(12)
      logical :: LKECHO
    end subroutine ESIN_IFACE
    subroutine ESNOAU_IFACE(PASKEY,LKECHO)
      implicit none
      character(len=8) :: PASKEY
      logical :: LKECHO
    end subroutine ESNOAU_IFACE
    subroutine ESKEY_IFACE(KEY,PASKEY)
      implicit none
      integer :: KEY
      character(len=8) :: PASKEY
    end subroutine ESKEY_IFACE
  end interface

  procedure(ESIN_IFACE), pointer :: ESIN_IMPL => null()
  procedure(ESNOAU_IFACE), pointer :: ESNOAU_IMPL => null()
  procedure(ESKEY_IFACE), pointer :: ESKEY_IMPL => null()

contains

  subroutine ESIN_BIND(IMPL)
    procedure(ESIN_IFACE) :: IMPL
    ESIN_IMPL => IMPL
  end subroutine ESIN_BIND

  subroutine ESIN(PASKEY,ARRAY,LNOTBK,KARD,LKECHO)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    character(len=8) :: PASKEY
    real :: ARRAY(12)
    logical :: LNOTBK(12)
    character(len=10) :: KARD(12)
    logical :: LKECHO
    if (.not.associated(ESIN_IMPL)) call DISPATCH_UNBOUND('ESIN')
    call ESIN_IMPL(PASKEY,ARRAY,LNOTBK,KARD,LKECHO)
  end subroutine ESIN

  subroutine ESNOAU_BIND(IMPL)
    procedure(ESNOAU_IFACE) :: IMPL
    ESNOAU_IMPL => IMPL
  end subroutine ESNOAU_BIND

  subroutine ESNOAU(PASKEY,LKECHO)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    character(len=8) :: PASKEY
    logical :: LKECHO
    if (.not.associated(ESNOAU_IMPL)) call DISPATCH_UNBOUND('ESNOAU')
    call ESNOAU_IMPL(PASKEY,LKECHO)
  end subroutine ESNOAU

  subroutine ESKEY_BIND(IMPL)
    procedure(ESKEY_IFACE) :: IMPL
    ESKEY_IMPL => IMPL
  end subroutine ESKEY_BIND

  subroutine ESKEY(KEY,PASKEY)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: KEY
    character(len=8) :: PASKEY
    if (.not.associated(ESKEY_IMPL)) call DISPATCH_UNBOUND('ESKEY')
    call ESKEY_IMPL(KEY,PASKEY)
  end subroutine ESKEY

end module ESIN_MOD
