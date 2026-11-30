!====================================!
!   Read the current date and time   !
!====================================!
! BASE $Id$
! External compatibility wrapper for GRDTIM_MOD's GRDTIM (MOD10a). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine GRDTIM(DAT,TIM)
  use GRDTIM_MOD, only: GRDTIM_CHECKED => GRDTIM
  implicit none
  character(len=10) :: DAT
  character(len=8) :: TIM
  call GRDTIM_CHECKED(DAT,TIM)
  return
end subroutine GRDTIM
