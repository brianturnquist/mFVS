!=================!
!   rd : rdjump   !
!=================!
! RD $Id$
! External compatibility wrapper for RDJUMP_MOD's RDJUMP (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDJUMP()
  use RDJUMP_MOD, only: RDJUMP_CHECKED => RDJUMP
  implicit none
  call RDJUMP_CHECKED()
  return
end subroutine RDJUMP
