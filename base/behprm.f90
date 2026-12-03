!====================================!
!   Compute Behre taper parameters   !
!====================================!
! BASE $Id$
! External compatibility wrappers for BEHPRM_MOD's BEHPRM (MOD13c). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine BEHPRM(VMAX,D,H,BARK,LCONE)
  use BEHPRM_MOD, only: BEHPRM_CHECKED => BEHPRM
  implicit none
  real :: VMAX
  real :: D
  real :: H
  real :: BARK
  logical :: LCONE
  call BEHPRM_CHECKED(VMAX,D,H,BARK,LCONE)
  return
end subroutine BEHPRM
