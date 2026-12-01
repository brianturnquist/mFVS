!===================!
!   rd : rdblk1wc   !
!===================!
! RD $Id$
! External compatibility wrapper for RDBLK1WC_MOD's RDBLK1_WC (SP08 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine RDBLK1_WC()
  use RDBLK1WC_MOD, only: RDBLK1_WC_CHECKED => RDBLK1_WC
  implicit none
  call RDBLK1_WC_CHECKED()
  return
end subroutine RDBLK1_WC
