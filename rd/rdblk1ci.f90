!===================!
!   rd : rdblk1ci   !
!===================!
! RD $Id$
! External compatibility wrapper for RDBLK1CI_MOD's RDBLK1_CI (SP08 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine RDBLK1_CI()
  use RDBLK1CI_MOD, only: RDBLK1_CI_CHECKED => RDBLK1_CI
  implicit none
  call RDBLK1_CI_CHECKED()
  return
end subroutine RDBLK1_CI
