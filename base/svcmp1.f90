!=================================!
!   Stand visualization: SVCMP1   !
!=================================!
! BASE $Id$
! External compatibility wrappers for SVCMP1_MOD's SVCMP1 (MOD13d). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SVCMP1()
  use SVCMP1_MOD, only: SVCMP1_CHECKED => SVCMP1
  implicit none
  call SVCMP1_CHECKED()
  return
end subroutine SVCMP1
