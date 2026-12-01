!=================!
!   rd : rdbout   !
!=================!
! RD $Id$
! External compatibility wrapper for RDBOUT_MOD's RDBOUT (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDBOUT()
  use RDBOUT_MOD, only: RDBOUT_CHECKED => RDBOUT
  implicit none
  call RDBOUT_CHECKED()
  return
end subroutine RDBOUT
