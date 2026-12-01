!=================!
!   rd : rdiout   !
!=================!
! RD $Id$
! External compatibility wrapper for RDIOUT_MOD's RDIOUT (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDIOUT()
  use RDIOUT_MOD, only: RDIOUT_CHECKED => RDIOUT
  implicit none
  call RDIOUT_CHECKED()
  return
end subroutine RDIOUT
