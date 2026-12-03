!=====================!
!   Reset stand age   !
!=====================!
! BASE $Id$
! External compatibility wrappers for RESAGE_MOD's RESAGE (MOD13c). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine RESAGE()
  use RESAGE_MOD, only: RESAGE_CHECKED => RESAGE
  implicit none
  call RESAGE_CHECKED()
  return
end subroutine RESAGE
