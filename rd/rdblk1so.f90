!===================!
!   rd : rdblk1so   !
!===================!
! RD $Id$
! External compatibility wrapper for RDBLK1SO_MOD's RDBLK1_SO (SP08 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine RDBLK1_SO()
  use RDBLK1SO_MOD, only: RDBLK1_SO_CHECKED => RDBLK1_SO
  implicit none
  call RDBLK1_SO_CHECKED()
  return
end subroutine RDBLK1_SO
