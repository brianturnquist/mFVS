!===================!
!   rd : rdblk1ws   !
!===================!
! RD $Id$
! External compatibility wrapper for RDBLK1WS_MOD's RDBLK1_WS (SP08 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine RDBLK1_WS()
  use RDBLK1WS_MOD, only: RDBLK1_WS_CHECKED => RDBLK1_WS
  implicit none
  call RDBLK1_WS_CHECKED()
  return
end subroutine RDBLK1_WS
