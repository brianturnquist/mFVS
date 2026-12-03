!=================================!
!   Convert azimuths to radians   !
!=================================!
! BASE $Id$
! External compatibility wrappers for TRNASP_MOD's TRNASP (MOD13c). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine TRNASP()
  use TRNASP_MOD, only: TRNASP_CHECKED => TRNASP
  implicit none
  call TRNASP_CHECKED()
  return
end subroutine TRNASP
