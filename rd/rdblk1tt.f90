!===================!
!   rd : rdblk1tt   !
!===================!
! RD $Id$
! External compatibility wrapper for RDBLK1TT_MOD's RDBLK1_TT (SP08 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine RDBLK1_TT()
  use RDBLK1TT_MOD, only: RDBLK1_TT_CHECKED => RDBLK1_TT
  implicit none
  call RDBLK1_TT_CHECKED()
  return
end subroutine RDBLK1_TT
