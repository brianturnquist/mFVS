!================!
!   rd : rdowi   !
!================!
! RD $Id$
! External compatibility wrapper for RDOWI_MOD's RDOWI (SP08 + MOD14). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine RDOWI()
  use RDOWI_MOD, only: RDOWI_CHECKED => RDOWI
  implicit none
  call RDOWI_CHECKED()
  return
end subroutine RDOWI
