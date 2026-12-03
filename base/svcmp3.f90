!=================================!
!   Stand visualization: SVCMP3   !
!=================================!
! BASE $Id$
! External compatibility wrappers for SVCMP3_MOD's SVCMP3 (MOD13d). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SVCMP3()
  use SVCMP3_MOD, only: SVCMP3_CHECKED => SVCMP3
  implicit none
  call SVCMP3_CHECKED()
  return
end subroutine SVCMP3
