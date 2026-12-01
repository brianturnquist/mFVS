!=================!
!   rd : rdblk1   !
!=================!
! RD $Id$
! External compatibility wrapper for RDBLK1_MOD's RDBLK1_KT (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDBLK1_KT()
  use RDBLK1_MOD, only: RDBLK1_KT_CHECKED => RDBLK1_KT
  implicit none
  call RDBLK1_KT_CHECKED()
  return
end subroutine RDBLK1_KT
