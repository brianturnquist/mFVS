!================!
!   rd : rdbb3   !
!================!
! RD $Id$
! External compatibility wrapper for RDBB3_MOD's RDBB3 (SP08 + MOD14). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine RDBB3()
  use RDBB3_MOD, only: RDBB3_CHECKED => RDBB3
  implicit none
  call RDBB3_CHECKED()
  return
end subroutine RDBB3
