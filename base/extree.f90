!=====================================!
!   Select example trees for output   !
!=====================================!
! BASE $Id$
! External compatibility wrappers for EXTREE_MOD's EXTREE (MOD13e). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine EXTREE()
  use EXTREE_MOD, only: EXTREE_CHECKED => EXTREE
  implicit none
  call EXTREE_CHECKED()
  return
end subroutine EXTREE
