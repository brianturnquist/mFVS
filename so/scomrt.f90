!=================!
!   so : scomrt   !
!=================!
! SO $Id$
! External compatibility wrapper for SCOMRT_MOD's SCOMRT (MOD12f). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine SCOMRT(TOKILL,DEBUG,SUMKIL)
  use SCOMRT_MOD, only: SCOMRT_CHECKED => SCOMRT
  implicit none
  real :: TOKILL
  logical :: DEBUG
  real :: SUMKIL
  call SCOMRT_CHECKED(TOKILL,DEBUG,SUMKIL)
  return
end subroutine SCOMRT
