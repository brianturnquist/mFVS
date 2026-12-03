!===========================================!
!   Compute and calibrate diameter growth   !
!===========================================!
! VBASE $Id$
! External compatibility wrappers for DGDRIV_MOD's DGDRIV (MOD13f). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine DGDRIV()
  use DGDRIV_MOD, only: DGDRIV_CHECKED => DGDRIV
  implicit none
  call DGDRIV_CHECKED()
  return
end subroutine DGDRIV
