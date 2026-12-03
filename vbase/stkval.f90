!====================!
!   vbase : stkval   !
!====================!
! VBASE $Id$
! External compatibility wrappers for STKVAL_MOD's STKVAL (MOD13c). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine STKVAL(S)
  use STKVAL_MOD, only: STKVAL_CHECKED => STKVAL
  implicit none
  real :: S(210)
  call STKVAL_CHECKED(S)
  return
end subroutine STKVAL
