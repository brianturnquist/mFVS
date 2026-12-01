!=================!
!   rd : rdsout   !
!=================!
! RD $Id$
! External compatibility wrapper for RDSOUT_MOD's RDSOUT (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDSOUT()
  use RDSOUT_MOD, only: RDSOUT_CHECKED => RDSOUT
  implicit none
  call RDSOUT_CHECKED()
  return
end subroutine RDSOUT
