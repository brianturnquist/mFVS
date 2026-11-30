!===========================!
!   dbsqlite : dbsfmcanpr   !
!===========================!
! DBSQLITE $Id$
! External compatibility wrapper for DBSFMCANPR_MOD's DBSFMCANPR (MOD11e). It
! keeps the legacy external symbol and argument types for API clients and any
! caller not yet using the module.
subroutine DBSFMCANPR(IYEAR,CRFILL,NPLT)
  use DBSFMCANPR_MOD, only: DBSFMCANPR_CHECKED => DBSFMCANPR
  implicit none
  integer :: IYEAR
  real    :: CRFILL(400)
  character(len=26) :: NPLT
  call DBSFMCANPR_CHECKED(IYEAR,CRFILL,NPLT)
  return
end subroutine DBSFMCANPR
