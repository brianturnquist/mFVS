!===================!
!   rd : rdblk1bm   !
!===================!
! RD $Id$
! External compatibility wrapper for RDBLK1BM_MOD's RDBLK1_BM (SP08 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine RDBLK1_BM()
  use RDBLK1BM_MOD, only: RDBLK1_BM_CHECKED => RDBLK1_BM
  implicit none
  call RDBLK1_BM_CHECKED()
  return
end subroutine RDBLK1_BM
