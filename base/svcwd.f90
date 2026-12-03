!================================!
!   Stand visualization: SVCWD   !
!================================!
! BASE $Id$
! External compatibility wrappers for SVCWD_MOD's SVCWD (MOD13d). It keeps the
! legacy external symbol and argument types for API clients and any caller not
! yet using the module.

subroutine SVCWD(IYEAR)
  use SVCWD_MOD, only: SVCWD_CHECKED => SVCWD
  implicit none
  integer :: IYEAR
  call SVCWD_CHECKED(IYEAR)
  return
end subroutine SVCWD
