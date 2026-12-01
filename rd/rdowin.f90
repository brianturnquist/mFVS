!=================!
!   rd : rdowin   !
!=================!
! RD $Id$
! External compatibility wrapper for RDOWIN_MOD's RDOWIN (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDOWIN()
  use RDOWIN_MOD, only: RDOWIN_CHECKED => RDOWIN
  implicit none
  call RDOWIN_CHECKED()
  return
end subroutine RDOWIN
