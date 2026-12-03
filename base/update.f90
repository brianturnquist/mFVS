!=============================!
!   Apply growth increments   !
!=============================!
! BASE $Id$
! External compatibility wrappers for UPDATE_MOD's UPDATE (MOD13e). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine UPDATE()
  use UPDATE_MOD, only: UPDATE_CHECKED => UPDATE
  implicit none
  call UPDATE_CHECKED()
  return
end subroutine UPDATE
