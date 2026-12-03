!================================================!
!   Read volume standards and equation options   !
!================================================!
! BASE $Id$
! External compatibility wrappers for VOLKEY_MOD's VOLKEY (MOD13c). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine VOLKEY(DEBUG)
  use VOLKEY_MOD, only: VOLKEY_CHECKED => VOLKEY
  implicit none
  logical :: DEBUG
  call VOLKEY_CHECKED(DEBUG)
  return
end subroutine VOLKEY
