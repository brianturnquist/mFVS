!===================!
!   rd : rdblk1em   !
!===================!
! RD $Id$
! External compatibility wrapper for RDBLK1EM_MOD's RDBLK1_EM (SP08 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine RDBLK1_EM()
  use RDBLK1EM_MOD, only: RDBLK1_EM_CHECKED => RDBLK1_EM
  implicit none
  call RDBLK1_EM_CHECKED()
  return
end subroutine RDBLK1_EM
