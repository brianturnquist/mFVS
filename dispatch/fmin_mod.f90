!=====================!
!   dispatch : fmin   !
!=====================!
! DISPATCH $Id$
! Per-variant dispatcher for FMIN, FMKEY, FMKEYDMP, FMKEYRDR (SP11 + MOD14).
! Callers import the names from this module, so the compiler checks their
! arguments. Each call goes to the implementation that the variant table binds at selection. Implementations: FMIN_BASE (AK, BM, CA, CI, CR, CS,
! EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS); FMIN_METRIC
! (BC, ON). dispatch/fmin_ext.f90 keeps the legacy external symbols (FMIN,
! FMKEY, FMKEYDMP, FMKEYRDR) for callers outside the model.
module FMIN_MOD
  implicit none
  private

  include 'PRGPRM.f90'

  public :: FMIN, FMIN_BIND, FMKEY, FMKEY_BIND, FMKEYDMP, FMKEYDMP_BIND
  public :: FMKEYRDR, FMKEYRDR_BIND

  public :: FMIN_IFACE
  public :: FMKEY_IFACE
  public :: FMKEYDMP_IFACE
  public :: FMKEYRDR_IFACE

  abstract interface
    subroutine FMIN_IFACE(ICALL,NSP,LKECHO)
      import :: MAXSP
      implicit none
      integer :: ICALL
      character(len=4) :: NSP(MAXSP,3)
      logical :: LKECHO
    end subroutine FMIN_IFACE
    subroutine FMKEY_IFACE(KEY,PASKEY)
      implicit none
      integer :: KEY
      character(len=8) :: PASKEY
    end subroutine FMKEY_IFACE
    subroutine FMKEYDMP_IFACE(IOUT,IRECNT,KEYWRD,ARRAY,KARD,NVALS)
      implicit none
      integer :: IOUT
      integer :: IRECNT
      character(len=8) :: KEYWRD
      real :: ARRAY(NVALS)
      character(len=10) :: KARD(*)
      integer :: NVALS
    end subroutine FMKEYDMP_IFACE
    subroutine FMKEYRDR_IFACE(INUNIT,IOUT,LDEBUG,KEYWRD,LNOTBK,ARRAY,IRECNT,KODE,KARD,LFLAG,NVALS)
      implicit none
      integer :: INUNIT
      integer :: IOUT
      logical :: LDEBUG
      character(len=8) :: KEYWRD
      logical :: LNOTBK(NVALS)
      real :: ARRAY(NVALS)
      integer :: IRECNT
      integer :: KODE
      character(len=10) :: KARD(NVALS)
      logical :: LFLAG
      integer :: NVALS
    end subroutine FMKEYRDR_IFACE
  end interface

  procedure(FMIN_IFACE), pointer :: FMIN_IMPL => null()
  procedure(FMKEY_IFACE), pointer :: FMKEY_IMPL => null()
  procedure(FMKEYDMP_IFACE), pointer :: FMKEYDMP_IMPL => null()
  procedure(FMKEYRDR_IFACE), pointer :: FMKEYRDR_IMPL => null()

contains

  subroutine FMIN_BIND(IMPL)
    procedure(FMIN_IFACE) :: IMPL
    FMIN_IMPL => IMPL
  end subroutine FMIN_BIND

  subroutine FMIN(ICALL,NSP,LKECHO)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ICALL
    character(len=4) :: NSP(MAXSP,3)
    logical :: LKECHO
    if (.not.associated(FMIN_IMPL)) call DISPATCH_UNBOUND('FMIN')
    call FMIN_IMPL(ICALL,NSP,LKECHO)
  end subroutine FMIN

  subroutine FMKEY_BIND(IMPL)
    procedure(FMKEY_IFACE) :: IMPL
    FMKEY_IMPL => IMPL
  end subroutine FMKEY_BIND

  subroutine FMKEY(KEY,PASKEY)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: KEY
    character(len=8) :: PASKEY
    if (.not.associated(FMKEY_IMPL)) call DISPATCH_UNBOUND('FMKEY')
    call FMKEY_IMPL(KEY,PASKEY)
  end subroutine FMKEY

  subroutine FMKEYDMP_BIND(IMPL)
    procedure(FMKEYDMP_IFACE) :: IMPL
    FMKEYDMP_IMPL => IMPL
  end subroutine FMKEYDMP_BIND

  subroutine FMKEYDMP(IOUT,IRECNT,KEYWRD,ARRAY,KARD,NVALS)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: IOUT
    integer :: IRECNT
    character(len=8) :: KEYWRD
    real :: ARRAY(NVALS)
    character(len=10) :: KARD(*)
    integer :: NVALS
    if (.not.associated(FMKEYDMP_IMPL)) call DISPATCH_UNBOUND('FMKEYDMP')
    call FMKEYDMP_IMPL(IOUT,IRECNT,KEYWRD,ARRAY,KARD,NVALS)
  end subroutine FMKEYDMP

  subroutine FMKEYRDR_BIND(IMPL)
    procedure(FMKEYRDR_IFACE) :: IMPL
    FMKEYRDR_IMPL => IMPL
  end subroutine FMKEYRDR_BIND

  subroutine FMKEYRDR(INUNIT,IOUT,LDEBUG,KEYWRD,LNOTBK,ARRAY,IRECNT,KODE,KARD,LFLAG,NVALS)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: INUNIT
    integer :: IOUT
    logical :: LDEBUG
    character(len=8) :: KEYWRD
    logical :: LNOTBK(NVALS)
    real :: ARRAY(NVALS)
    integer :: IRECNT
    integer :: KODE
    character(len=10) :: KARD(NVALS)
    logical :: LFLAG
    integer :: NVALS
    if (.not.associated(FMKEYRDR_IMPL)) call DISPATCH_UNBOUND('FMKEYRDR')
    call FMKEYRDR_IMPL(INUNIT,IOUT,LDEBUG,KEYWRD,LNOTBK,ARRAY,IRECNT,KODE,KARD,LFLAG,NVALS)
  end subroutine FMKEYRDR

end module FMIN_MOD
