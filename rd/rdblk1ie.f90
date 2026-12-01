!===================!
!   rd : rdblk1ie   !
!===================!
! RD $Id$
! External compatibility wrapper for RDBLK1IE_MOD's RDBLK1_IE (SP08 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine RDBLK1_IE()
  use RDBLK1IE_MOD, only: RDBLK1_IE_CHECKED => RDBLK1_IE
  implicit none
  call RDBLK1_IE_CHECKED()
  return
end subroutine RDBLK1_IE
