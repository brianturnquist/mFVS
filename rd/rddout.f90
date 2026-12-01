!=================!
!   rd : rddout   !
!=================!
! RD $Id$
! External compatibility wrapper for RDDOUT_MOD's RDDOUT (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDDOUT()
  use RDDOUT_MOD, only: RDDOUT_CHECKED => RDDOUT
  implicit none
  call RDDOUT_CHECKED()
  return
end subroutine RDDOUT
