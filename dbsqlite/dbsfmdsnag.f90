!===========================!
!   dbsqlite : dbsfmdsnag   !
!===========================!
! DBSQLITE $Id$
! External compatibility wrapper for DBSFMDSNAG_MOD's DBSFMDSNAG (MOD11e). It
! keeps the legacy external symbol and argument types for API clients and any
! caller not yet using the module.
subroutine DBSFMDSNAG(IYEAR,SDBH,SHTH,SHTS,SVLH,SVLS,SDH,SDS,YRLAST,KODE)
  use DBSFMDSNAG_MOD, only: DBSFMDSNAG_CHECKED => DBSFMDSNAG
  implicit none
  include 'PRGPRM.f90'
  integer :: IYEAR,YRLAST,KODE
  real    :: SDBH(MAXSP,100,6),SHTH(MAXSP,100,6),SHTS(MAXSP,100,6),&
       & SVLH(MAXSP,100,6),SVLS(MAXSP,100,6),SDH(MAXSP,100,6),&
       & SDS(MAXSP,100,6)
  call DBSFMDSNAG_CHECKED(IYEAR,SDBH,SHTH,SHTS,SVLH,SVLS,SDH,SDS,YRLAST,KODE)
  return
end subroutine DBSFMDSNAG
