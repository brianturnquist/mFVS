!================!
!   rd : rdbb4   !
!================!
! RD $Id$
! External compatibility wrapper for RDBB4_MOD's RDBB4 (SP08 + MOD14). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine RDBB4()
  use RDBB4_MOD, only: RDBB4_CHECKED => RDBB4
  implicit none
  call RDBB4_CHECKED()
  return
end subroutine RDBB4
