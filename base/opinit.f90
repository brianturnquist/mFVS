!====================================!
!   Initialize activity scheduling   !
!====================================!
! BASE $Id$
! External compatibility wrappers for OPINIT_MOD's OPINIT (MOD13b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine OPINIT()
  use OPINIT_MOD, only: OPINIT_CHECKED => OPINIT
  implicit none
  call OPINIT_CHECKED()
  return
end subroutine OPINIT
