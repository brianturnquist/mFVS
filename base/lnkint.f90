!===============================!
!   Initialize activity links   !
!===============================!
! BASE $Id$
! External compatibility wrappers for LNKINT_MOD's LNKINT (MOD13b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine LNKINT()
  use LNKINT_MOD, only: LNKINT_CHECKED => LNKINT
  implicit none
  call LNKINT_CHECKED()
  return
end subroutine LNKINT
