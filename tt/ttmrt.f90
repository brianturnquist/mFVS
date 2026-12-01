!================!
!   tt : ttmrt   !
!================!
! TT $Id$
! External compatibility wrapper for TTMRT_MOD's TTMRT (MOD12f). It keeps the
! legacy external symbol and argument types for any caller not using the
! module.
subroutine TTMRT(TOKILL,DEBUG,SUMKIL)
  use TTMRT_MOD, only: TTMRT_CHECKED => TTMRT
  implicit none
  real :: TOKILL
  logical :: DEBUG
  real :: SUMKIL
  call TTMRT_CHECKED(TOKILL,DEBUG,SUMKIL)
  return
end subroutine TTMRT
