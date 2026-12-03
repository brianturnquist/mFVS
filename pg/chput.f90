!================!
!   pg : chput   !
!================!
! PG $Id$
! External compatibility wrappers for CHPUT_MOD's CHPUT (MOD13g). It keeps the
! legacy external symbol and argument types for API clients and any caller not
! yet using the module.

subroutine CHPUT()
  use CHPUT_MOD, only: CHPUT_CHECKED => CHPUT
  implicit none
  call CHPUT_CHECKED()
  return
end subroutine CHPUT
