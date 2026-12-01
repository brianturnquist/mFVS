!===================!
!   rd : rdblk1nc   !
!===================!
! RD $Id$
! External compatibility wrapper for RDBLK1NC_MOD's RDBLK1_NC (SP08 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine RDBLK1_NC()
  use RDBLK1NC_MOD, only: RDBLK1_NC_CHECKED => RDBLK1_NC
  implicit none
  call RDBLK1_NC_CHECKED()
  return
end subroutine RDBLK1_NC
