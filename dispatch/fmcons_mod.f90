!=======================!
!   dispatch : fmcons   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for FMCONS (SP11 + MOD14). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant table binds at selection.
! Implementations: FMCONS_SO (SO); FMCONS_SHARED (all other variants).
module FMCONS_MOD
  implicit none
  private

  public :: FMCONS, FMCONS_BIND

  public :: FMCONS_IFACE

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
