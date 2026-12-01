!======================================================!
!   Distribute mortality by percentile and tolerance   !
!======================================================!
! AK $Id$
! External compatibility wrapper for SEAMRT_MOD's SEAMRT (MOD12f). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine SEAMRT(TOKILL,DEBUG,SUMKIL)
  use SEAMRT_MOD, only: SEAMRT_CHECKED => SEAMRT
  implicit none
  real :: TOKILL
  logical :: DEBUG
  real :: SUMKIL
  call SEAMRT_CHECKED(TOKILL,DEBUG,SUMKIL)
  return
end subroutine SEAMRT
