!================!
!   rd : rdend   !
!================!
! RD $Id$
! External compatibility wrapper for RDEND_MOD's RDEND (SP08 + MOD14). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine RDEND()
  use RDEND_MOD, only: RDEND_CHECKED => RDEND
  implicit none
  call RDEND_CHECKED()
  return
end subroutine RDEND
