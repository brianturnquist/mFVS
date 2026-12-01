!=======================!
!   dispatch : exfert   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for the fertilization extension's entry points FFIN
! and FFERT (SP08 + MOD14). Callers import the names from this module, so the
! compiler checks their arguments. Each call goes to the implementation that
! the variant's BINDIMPL routine bound when the program or library was loaded
! (base/blkinit.c runs BLKINIT, which calls it): a variant that links the
! extension binds its real routines, and one that does not binds the stubs that
! reproduce the former stub library. Implementations by suffix: _BASE (AK, BM,
! CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC,
! WS); the stubs (BC, ON). dispatch/exfert_ext.f90 keeps the legacy external
! symbols for callers outside the model.
module EXFERT_MOD
  implicit none
  private

  public :: FFIN, FFIN_BIND, FFERT, FFERT_BIND

  abstract interface
    subroutine FFIN_IFACE(JOSTND,IRECNT,KEYWRD,ARRAY,LNOTBK,KARD,IPRMPT,ICYC,IREAD,LKECHO)
      implicit none
      integer :: JOSTND
      integer :: IRECNT
      character(len=8) :: KEYWRD
      real :: ARRAY(12)
      logical :: LNOTBK(12)
      character(len=10) :: KARD(12)
      integer :: IPRMPT
      integer :: ICYC
      integer :: IREAD
      logical :: LKECHO
    end subroutine FFIN_IFACE
    subroutine FFERT_IFACE()
      implicit none
    end subroutine FFERT_IFACE
  end interface

  procedure(FFIN_IFACE), pointer :: FFIN_IMPL => null()
  procedure(FFERT_IFACE), pointer :: FFERT_IMPL => null()

contains

  subroutine FFIN_BIND(IMPL)
    procedure(FFIN_IFACE) :: IMPL
    FFIN_IMPL => IMPL
  end subroutine FFIN_BIND

  subroutine FFIN(JOSTND,IRECNT,KEYWRD,ARRAY,LNOTBK,KARD,IPRMPT,ICYC,IREAD,LKECHO)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: JOSTND
    integer :: IRECNT
    character(len=8) :: KEYWRD
    real :: ARRAY(12)
    logical :: LNOTBK(12)
    character(len=10) :: KARD(12)
    integer :: IPRMPT
    integer :: ICYC
    integer :: IREAD
    logical :: LKECHO
    if (.not.associated(FFIN_IMPL)) call DISPATCH_UNBOUND('FFIN')
    call FFIN_IMPL(JOSTND,IRECNT,KEYWRD,ARRAY,LNOTBK,KARD,IPRMPT,ICYC,IREAD,LKECHO)
  end subroutine FFIN

  subroutine FFERT_BIND(IMPL)
    procedure(FFERT_IFACE) :: IMPL
    FFERT_IMPL => IMPL
  end subroutine FFERT_BIND

  subroutine FFERT()
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    if (.not.associated(FFERT_IMPL)) call DISPATCH_UNBOUND('FFERT')
    call FFERT_IMPL()
  end subroutine FFERT

end module EXFERT_MOD
