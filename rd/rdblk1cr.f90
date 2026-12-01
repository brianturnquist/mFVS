!===================!
!   rd : rdblk1cr   !
!===================!
! RD $Id$
! External compatibility wrapper for RDBLK1CR_MOD's RDBLK1_CR (SP08 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine RDBLK1_CR()
  use RDBLK1CR_MOD, only: RDBLK1_CR_CHECKED => RDBLK1_CR
  implicit none
  call RDBLK1_CR_CHECKED()
  return
end subroutine RDBLK1_CR
