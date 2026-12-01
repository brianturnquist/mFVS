!=================!
!   rd : rdinup   !
!=================!
! RD $Id$
! External compatibility wrapper for RDINUP_MOD's RDINUP (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDINUP()
  use RDINUP_MOD, only: RDINUP_CHECKED => RDINUP
  implicit none
  call RDINUP_CHECKED()
  return
end subroutine RDINUP
