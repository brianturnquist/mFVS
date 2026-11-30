!========================!
!   dbsqlite : dbsinit   !
!========================!
! DBSQLITE $Id$
! External compatibility wrappers for DBSINIT_MOD's DBSINIT and DBSACTV
! (MOD11d). They keep the legacy external symbols and argument types for API
! clients and any caller not yet using the module.
subroutine DBSINIT
  use DBSINIT_MOD, only: DBSINIT_CHECKED => DBSINIT
  implicit none
  call DBSINIT_CHECKED
  return
end subroutine DBSINIT

subroutine DBSACTV(LACTV)
  use DBSINIT_MOD, only: DBSACTV_CHECKED => DBSACTV
  implicit none
  logical :: LACTV
  call DBSACTV_CHECKED(LACTV)
  return
end subroutine DBSACTV
