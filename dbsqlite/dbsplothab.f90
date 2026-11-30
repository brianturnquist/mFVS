!===========================!
!   dbsqlite : dbsplothab   !
!===========================!
! DBSQLITE $Id: dbsstats.f 2620 2019-03-08 18:22:51Z nickcrookston $
! External compatibility wrapper for DBSPLOTHAB_MOD's DBSPLOTHAB (MOD11g). It
! keeps the legacy external symbol and argument types for API clients and any
! caller not yet using the module.
subroutine DBSPLOTHAB(NUMPTS,HABTYP,SERIES,M)
  use DBSPLOTHAB_MOD, only: DBSPLOTHAB_CHECKED => DBSPLOTHAB
  implicit none
  integer :: NUMPTS,M
  character(len=47) :: HABTYP
  character(len=7) :: SERIES
  call DBSPLOTHAB_CHECKED(NUMPTS,HABTYP,SERIES,M)
  return
end subroutine DBSPLOTHAB
