!=================!
!   rd : rdinsd   !
!=================!
! RD $Id$
! External compatibility wrapper for RDINSD_MOD's RDINSD (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDINSD()
  use RDINSD_MOD, only: RDINSD_CHECKED => RDINSD
  implicit none
  call RDINSD_CHECKED()
  return
end subroutine RDINSD
