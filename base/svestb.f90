!=================================!
!   Stand visualization: SVESTB   !
!=================================!
! BASE $Id$
! External compatibility wrappers for SVESTB_MOD's SVESTB (MOD13d). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SVESTB(I1)
  use SVESTB_MOD, only: SVESTB_CHECKED => SVESTB
  implicit none
  integer :: I1
  call SVESTB_CHECKED(I1)
  return
end subroutine SVESTB
