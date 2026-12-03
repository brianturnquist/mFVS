!=====================================================!
!   Compute cycle length and growth autocorrelation   !
!=====================================================!
! BASE $Id$
! External compatibility wrappers for AUTCOR_MOD's AUTCOR (MOD13a). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine AUTCOR(COV,VRNEXT)
  use AUTCOR_MOD, only: AUTCOR_CHECKED => AUTCOR
  implicit none
  real :: COV
  real :: VRNEXT
  call AUTCOR_CHECKED(COV,VRNEXT)
  return
end subroutine AUTCOR
