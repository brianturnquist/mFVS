!========================================!
!   Compute indexed vector percentiles   !
!========================================!
! BASE $Id$
! External compatibility wrapper for PCTILE_MOD's PCTILE (MOD10b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine PCTILE(N,INDEX,CHAR,PERCNT,TOT)
  use PCTILE_MOD, only: PCTILE_CHECKED => PCTILE
  implicit none
  integer :: N,INDEX(*)
  real    :: CHAR(*),PERCNT(*),TOT
  call PCTILE_CHECKED(N,INDEX,CHAR,PERCNT,TOT)
  return
end subroutine PCTILE
