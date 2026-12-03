!=================================!
!   Stand visualization: SVCMP2   !
!=================================!
! BASE $Id$
! External compatibility wrappers for SVCMP2_MOD's SVCMP2 (MOD13d). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SVCMP2(ITARG,ISOUR)
  use SVCMP2_MOD, only: SVCMP2_CHECKED => SVCMP2
  implicit none
  integer :: ITARG
  integer :: ISOUR
  call SVCMP2_CHECKED(ITARG,ISOUR)
  return
end subroutine SVCMP2
