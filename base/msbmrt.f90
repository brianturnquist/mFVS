!============================================!
!   Compute mature stand breakup mortality   !
!============================================!
! BASE $Id$
! External compatibility wrappers for MSBMRT_MOD's MSBMRT (MOD13e). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine MSBMRT(EFFMRT,T2KILL,DLO,DHI,MFLAG,DEBUG)
  use MSBMRT_MOD, only: MSBMRT_CHECKED => MSBMRT
  implicit none
  real :: EFFMRT
  real :: T2KILL
  real :: DLO
  real :: DHI
  integer :: MFLAG
  logical :: DEBUG
  call MSBMRT_CHECKED(EFFMRT,T2KILL,DLO,DHI,MFLAG,DEBUG)
  return
end subroutine MSBMRT
