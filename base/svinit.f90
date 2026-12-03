!=================================!
!   Stand visualization: SVINIT   !
!=================================!
! BASE $Id$
! External compatibility wrappers for SVINIT_MOD's SVINIT (MOD13d). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SVINIT()
  use SVINIT_MOD, only: SVINIT_CHECKED => SVINIT
  implicit none
  call SVINIT_CHECKED()
  return
end subroutine SVINIT
