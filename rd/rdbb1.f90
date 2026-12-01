!================!
!   rd : rdbb1   !
!================!
! RD $Id$
! External compatibility wrapper for RDBB1_MOD's RDBB1 (SP08 + MOD14). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine RDBB1()
  use RDBB1_MOD, only: RDBB1_CHECKED => RDBB1
  implicit none
  call RDBB1_CHECKED()
  return
end subroutine RDBB1
