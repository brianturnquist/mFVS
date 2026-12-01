!===========================!
!   dispatch : dbsstandin   !
!===========================!
! DISPATCH $Id$
! Per-variant dispatcher for DBSSTANDIN (MOD12 + SP10). Callers import the
! names from this module, so the compiler checks their arguments. Each call
! goes to the implementation that the variant's BINDIMPL routine bound when
! the program or library was loaded (base/blkinit.c runs BLKINIT, which calls
! it). Implementations: DBSSTANDIN_METRIC (BC, ON); DBSSTANDIN_VDBSQLITE (AK,
! BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT,
! WC, WS). dispatch/dbsstandin_ext.f90 keeps the legacy external symbols
! (DBSSTANDIN) for callers outside the model.
module DBSSTANDIN_MOD
  implicit none
  private

  public :: DBSSTANDIN, DBSSTANDIN_BIND

  abstract interface
    subroutine DBSSTANDIN_IFACE(SQLSTR,LKECHO)
      implicit none
      character(len=*) :: SQLSTR
      logical :: LKECHO
    end subroutine DBSSTANDIN_IFACE
  end interface

  procedure(DBSSTANDIN_IFACE), pointer :: DBSSTANDIN_IMPL => null()

contains

  subroutine DBSSTANDIN_BIND(IMPL)
    procedure(DBSSTANDIN_IFACE) :: IMPL
    DBSSTANDIN_IMPL => IMPL
  end subroutine DBSSTANDIN_BIND

  subroutine DBSSTANDIN(SQLSTR,LKECHO)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    character(len=*) :: SQLSTR
    logical :: LKECHO
    if (.not.associated(DBSSTANDIN_IMPL)) call DISPATCH_UNBOUND('DBSSTANDIN')
    call DBSSTANDIN_IMPL(SQLSTR,LKECHO)
  end subroutine DBSSTANDIN

end module DBSSTANDIN_MOD
