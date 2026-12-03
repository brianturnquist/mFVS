!=====================================!
!   Create default stand label sets   !
!=====================================!
! BASE $Id$
! External compatibility wrappers for LBDSET_MOD's LBDSET (MOD13b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine LBDSET(JOSTND,LKECHO)
  use LBDSET_MOD, only: LBDSET_CHECKED => LBDSET
  implicit none
  integer :: JOSTND
  logical :: LKECHO
  call LBDSET_CHECKED(JOSTND,LKECHO)
  return
end subroutine LBDSET
