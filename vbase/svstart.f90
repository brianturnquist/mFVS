!=====================!
!   vbase : svstart   !
!=====================!
! VBASE $Id$
! External compatibility wrappers for SVSTART_MOD's SVSTART (MOD13d). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SVSTART()
  use SVSTART_MOD, only: SVSTART_CHECKED => SVSTART
  implicit none
  call SVSTART_CHECKED()
  return
end subroutine SVSTART
