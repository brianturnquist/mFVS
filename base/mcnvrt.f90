!===================!
!   base : mcnvrt   !
!===================!
! BASE $Id$
! External compatibility wrappers for MCNVRT_MOD's MCNVRT (MOD13b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine MCNVRT(IKEY,JD,P,X)
  use MCNVRT_MOD, only: MCNVRT_CHECKED => MCNVRT
  implicit none
  include     'METRIC.f90'
  integer :: IKEY
  integer :: JD
  real :: P(*)
  real :: X(N_METRIC_PRMS)
  call MCNVRT_CHECKED(IKEY,JD,P,X)
  return
end subroutine MCNVRT
