!======================================!
!   Initialize tree species pointers   !
!======================================!
! BASE $Id$
! External compatibility wrappers for SETUP_MOD's SETUP (MOD13c). It keeps the
! legacy external symbol and argument types for API clients and any caller not
! yet using the module.

subroutine SETUP()
  use SETUP_MOD, only: SETUP_CHECKED => SETUP
  implicit none
  call SETUP_CHECKED()
  return
end subroutine SETUP
