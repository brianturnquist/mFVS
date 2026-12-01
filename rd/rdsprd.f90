!=================!
!   rd : rdsprd   !
!=================!
! RD $Id$
! External compatibility wrapper for RDSPRD_MOD's RDSPRD (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDSPRD()
  use RDSPRD_MOD, only: RDSPRD_CHECKED => RDSPRD
  implicit none
  call RDSPRD_CHECKED()
  return
end subroutine RDSPRD
