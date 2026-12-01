!===================!
!   rd : rdblk1ec   !
!===================!
! RD $Id$
! External compatibility wrapper for RDBLK1EC_MOD's RDBLK1_EC (SP08 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine RDBLK1_EC()
  use RDBLK1EC_MOD, only: RDBLK1_EC_CHECKED => RDBLK1_EC
  implicit none
  call RDBLK1_EC_CHECKED()
  return
end subroutine RDBLK1_EC
