!===================!
!   rd : rdblk1pn   !
!===================!
! RD $Id$
! External compatibility wrapper for RDBLK1PN_MOD's RDBLK1_PN (SP08 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine RDBLK1_PN()
  use RDBLK1PN_MOD, only: RDBLK1_PN_CHECKED => RDBLK1_PN
  implicit none
  call RDBLK1_PN_CHECKED()
  return
end subroutine RDBLK1_PN
