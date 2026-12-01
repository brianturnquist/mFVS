!===================!
!   rd : rdblk1bc   !
!===================!
! RD $Id$
! External compatibility wrapper for RDBLK1BC_MOD's RDBLK1_BC (SP08 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine RDBLK1_BC()
  use RDBLK1BC_MOD, only: RDBLK1_BC_CHECKED => RDBLK1_BC
  implicit none
  call RDBLK1_BC_CHECKED()
  return
end subroutine RDBLK1_BC
