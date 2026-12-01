!================!
!   ut : utmrt   !
!================!
! UT $Id$
! External compatibility wrapper for UTMRT_MOD's UTMRT (MOD12f). It keeps the
! legacy external symbol and argument types for any caller not using the
! module.
subroutine UTMRT(TOKILL,DEBUG,SUMKIL)
  use UTMRT_MOD, only: UTMRT_CHECKED => UTMRT
  implicit none
  real :: TOKILL
  logical :: DEBUG
  real :: SUMKIL
  call UTMRT_CHECKED(TOKILL,DEBUG,SUMKIL)
  return
end subroutine UTMRT
