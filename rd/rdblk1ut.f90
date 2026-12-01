!===================!
!   rd : rdblk1ut   !
!===================!
! RD $Id$
! External compatibility wrapper for RDBLK1UT_MOD's RDBLK1_UT (SP08 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine RDBLK1_UT()
  use RDBLK1UT_MOD, only: RDBLK1_UT_CHECKED => RDBLK1_UT
  implicit none
  call RDBLK1_UT_CHECKED()
  return
end subroutine RDBLK1_UT
