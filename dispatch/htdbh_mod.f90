!======================!
!   dispatch : htdbh   !
!======================!
! DISPATCH $Id$
! Per-variant dispatcher for HTDBH (SP08 + MOD14). Callers import the name from
! this module, so the compiler checks their arguments. Each call goes to the
! implementation that the variant table binds at selection. SP23 can supply
! a donor equation, its species map and a donor forest index at run setup.
! HTDBH_EAST serves CS, LS, NE and ON. HTDBH_WEST_FAMILY_MOD provides the
! western native and donor equations. SN retains its own implementation.
! BC, CI, CR, EM, IE, TT and UT bind the stub.
module HTDBH_MOD
  implicit none
  private

  public :: HTDBH, HTDBH_BIND, HTDBH_SET_OVERRIDE

  public :: HTDBH_IFACE

  abstract interface
    subroutine HTDBH_IFACE(IFOR,ISPC,D,H,MODE)
      implicit none
      integer :: IFOR
      integer :: ISPC
      real :: D
      real :: H
      integer :: MODE
    end subroutine HTDBH_IFACE
  end interface

  type, public :: HTDBH_OVERRIDE
    procedure(HTDBH_IFACE), pointer, nopass :: EQUATION => null()
    integer, allocatable :: SPECIES(:)
    integer :: FOREST = 0
  end type HTDBH_OVERRIDE

  procedure(HTDBH_IFACE), pointer :: HTDBH_IMPL => null()
  type(HTDBH_OVERRIDE) :: ACTIVE_OVERRIDE

contains

  subroutine HTDBH_BIND(IMPL)
    procedure(HTDBH_IFACE) :: IMPL
    HTDBH_IMPL => IMPL
  end subroutine HTDBH_BIND

  subroutine HTDBH_SET_OVERRIDE(OVERRIDE)
    type(HTDBH_OVERRIDE), intent(in) :: OVERRIDE

    ! A successful run setup replaces the entire override, including when
    ! its caller chooses a new run with the default component.
    ACTIVE_OVERRIDE = OVERRIDE
  end subroutine HTDBH_SET_OVERRIDE

  subroutine HTDBH(IFOR,ISPC,D,H,MODE)
    use, intrinsic :: iso_fortran_env, only: error_unit
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: IFOR
    integer :: ISPC
    real :: D
    real :: H
    integer :: MODE
    integer :: MAPPED,FOREST
    if (.not.associated(HTDBH_IMPL)) call DISPATCH_UNBOUND('HTDBH')

    ! The donor sees its own species index and forest index. Pass copies so
    ! the caller's base forest and species indices are never changed.
    if (associated(ACTIVE_OVERRIDE%EQUATION)) then
       if (ISPC >= 1 .and. ISPC <= size(ACTIVE_OVERRIDE%SPECIES)) then
          MAPPED = ACTIVE_OVERRIDE%SPECIES(ISPC)
          if (MAPPED > 0) then
             FOREST = ACTIVE_OVERRIDE%FOREST
             call ACTIVE_OVERRIDE%EQUATION(FOREST,MAPPED,D,H,MODE)
             return
          end if
       end if
       write(error_unit,'(A,I0)') 'FVS height-diameter override has no donor species for base index ',ISPC
       error stop 1
    end if
    call HTDBH_IMPL(IFOR,ISPC,D,H,MODE)
  end subroutine HTDBH

end module HTDBH_MOD
