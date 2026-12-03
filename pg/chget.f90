!================!
!   pg : chget   !
!================!
! PG $Id$
! External compatibility wrappers for CHGET_MOD's CHGET (MOD13g). It keeps the
! legacy external symbol and argument types for API clients and any caller not
! yet using the module.

subroutine CHGET()
  use CHGET_MOD, only: CHGET_CHECKED => CHGET
  implicit none
  call CHGET_CHECKED()
  return
end subroutine CHGET
