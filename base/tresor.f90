!=====================================!
!   Sort and match tree identifiers   !
!=====================================!
! BASE $Id$
! External compatibility wrappers for TRESOR_MOD's TRESOR (MOD13e). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine TRESOR()
  use TRESOR_MOD, only: TRESOR_CHECKED => TRESOR
  implicit none
  call TRESOR_CHECKED()
  return
end subroutine TRESOR
