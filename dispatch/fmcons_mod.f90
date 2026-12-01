!=======================!
!   dispatch : fmcons   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for FMCONS (SP11 + MOD14). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the program
! or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: FMCONS_BC (BC, ON); FMCONS_IE (AK, BM, CA, CI, CR, CS, EC,
! EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, TT, UT, WC, WS); FMCONS_SO (SO).
! dispatch/fmcons_ext.f90 keeps the legacy external symbols (FMCONS) for
! callers outside the model.
module FMCONS_MOD
  implicit none
  private

  public :: FMCONS, FMCONS_BIND

  abstract interface
    subroutine FMCONS_IFACE(FMOIS,BTYPE,PLAREA,IYR,ICALL,PSMOKE,PSBURN)
      implicit none
      integer :: FMOIS
      integer :: BTYPE
      real :: PLAREA
      integer :: IYR
      integer :: ICALL
      real :: PSMOKE
      real :: PSBURN
    end subroutine FMCONS_IFACE
  end interface

  procedure(FMCONS_IFACE), pointer :: FMCONS_IMPL => null()

contains

  subroutine FMCONS_BIND(IMPL)
    procedure(FMCONS_IFACE) :: IMPL
    FMCONS_IMPL => IMPL
  end subroutine FMCONS_BIND

  subroutine FMCONS(FMOIS,BTYPE,PLAREA,IYR,ICALL,PSMOKE,PSBURN)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: FMOIS
    integer :: BTYPE
    real :: PLAREA
    integer :: IYR
    integer :: ICALL
    real :: PSMOKE
    real :: PSBURN
    if (.not.associated(FMCONS_IMPL)) call DISPATCH_UNBOUND('FMCONS')
    call FMCONS_IMPL(FMOIS,BTYPE,PLAREA,IYR,ICALL,PSMOKE,PSBURN)
  end subroutine FMCONS

end module FMCONS_MOD
