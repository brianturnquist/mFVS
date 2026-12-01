!=================!
!   bm : bmtmrt   !
!=================!
! BM $Id$
! External compatibility wrapper for BMTMRT_MOD's BMTMRT (MOD12f). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine BMTMRT(TOKILL,DEBUG,SUMKIL)
  use BMTMRT_MOD, only: BMTMRT_CHECKED => BMTMRT
  implicit none
  real :: TOKILL
  logical :: DEBUG
  real :: SUMKIL
  call BMTMRT_CHECKED(TOKILL,DEBUG,SUMKIL)
  return
end subroutine BMTMRT
