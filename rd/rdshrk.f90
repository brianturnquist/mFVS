!=================!
!   rd : rdshrk   !
!=================!
! RD $Id$
! External compatibility wrapper for RDSHRK_MOD's RDSHRK (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDSHRK()
  use RDSHRK_MOD, only: RDSHRK_CHECKED => RDSHRK
  implicit none
  call RDSHRK_CHECKED()
  return
end subroutine RDSHRK
