!=================================!
!   Stand visualization: SVGTPL   !
!=================================!
! BASE $Id$
! External compatibility wrappers for SVGTPL_MOD's SVGTPL (MOD13d). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SVGTPL()
  use SVGTPL_MOD, only: SVGTPL_CHECKED => SVGTPL
  implicit none
  call SVGTPL_CHECKED()
  return
end subroutine SVGTPL
