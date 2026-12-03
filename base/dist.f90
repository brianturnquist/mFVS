!===============================================!
!   Compute diameter distribution percentiles   !
!===============================================!
! BASE $Id$
! External compatibility wrappers for DIST_MOD's DIST (MOD13e). It keeps the
! legacy external symbol and argument types for API clients and any caller not
! yet using the module.

subroutine DIST(N,ATTR,PCTWK)
  use DIST_MOD, only: DIST_CHECKED => DIST
  implicit none
  integer :: N
  real :: ATTR(7)
  real :: PCTWK(*)
  call DIST_CHECKED(N,ATTR,PCTWK)
  return
end subroutine DIST
