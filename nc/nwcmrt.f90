!=================!
!   nc : nwcmrt   !
!=================!
! NC $Id$
! External compatibility wrapper for NWCMRT_MOD's NWCMRT (MOD12f). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine NWCMRT(TOKILL,DEBUG,SUMKIL)
  use NWCMRT_MOD, only: NWCMRT_CHECKED => NWCMRT
  implicit none
  real :: TOKILL
  logical :: DEBUG
  real :: SUMKIL
  call NWCMRT_CHECKED(TOKILL,DEBUG,SUMKIL)
  return
end subroutine NWCMRT
