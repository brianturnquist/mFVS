!==================================!
!   Find debugging request names   !
!==================================!
! BASE $Id$
! External compatibility wrappers for DBSCAN_MOD's DBSCAN (MOD13a). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine DBSCAN(LDEBG,SUBIN,NC,ICYC)
  use DBSCAN_MOD, only: DBSCAN_CHECKED => DBSCAN
  implicit none
  logical :: LDEBG
  character(len=*) :: SUBIN
  integer :: NC
  integer :: ICYC
  call DBSCAN_CHECKED(LDEBG,SUBIN,NC,ICYC)
  return
end subroutine DBSCAN
