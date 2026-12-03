!====================================!
!   Set debugging for all routines   !
!====================================!
! BASE $Id$
! External compatibility wrappers for DBALL_MOD's DBALL (MOD13a). It keeps the
! legacy external symbol and argument types for API clients and any caller not
! yet using the module.

subroutine DBALL(ICYC)
  use DBALL_MOD, only: DBALL_CHECKED => DBALL
  implicit none
  integer :: ICYC
  call DBALL_CHECKED(ICYC)
  return
end subroutine DBALL
