!==========================!
!   dbsqlite : dbsfmlink   !
!==========================!
! DBSQLITE $Id$
! External compatibility wrapper for DBSFMLINK_MOD's DBSFMLINK (MOD11e). It
! keeps the legacy external symbol and argument types for API clients and any
! caller not yet using the module.
subroutine DBSFMLINK(I)
  use DBSFMLINK_MOD, only: DBSFMLINK_CHECKED => DBSFMLINK
  implicit none
  integer :: I
  call DBSFMLINK_CHECKED(I)
  return
end subroutine DBSFMLINK
