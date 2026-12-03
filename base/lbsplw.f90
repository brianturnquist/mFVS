!===============================!
!   Write stand policy labels   !
!===============================!
! BASE $Id$
! External compatibility wrappers for LBSPLW_MOD's LBSPLW (MOD13b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine LBSPLW(JOSTND)
  use LBSPLW_MOD, only: LBSPLW_CHECKED => LBSPLW
  implicit none
  integer :: JOSTND
  call LBSPLW_CHECKED(JOSTND)
  return
end subroutine LBSPLW
