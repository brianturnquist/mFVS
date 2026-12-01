!=============================================!
!   canada/newmist : dbsmisdm                 !
!=============================================!
! CANADA-NEWMIST $Id$
!   DATABASE OUTPUT FOR THE CANADIAN (DM) DWARF MISTLETOE MODEL TABLES
!   (MOVED FROM metric/dbsqlite/dbsmis.f90; BC ONLY)
! External compatibility wrappers for DBSMISDM_MOD's DBSMIS5 and DBSMIS6 (SP08
! + MOD14). They keep the legacy external symbol and argument types for any
! caller not using the module.
subroutine DBSMIS5(IYEAR,KODE)
  use DBSMISDM_MOD, only: DBSMIS5_CHECKED => DBSMIS5
  implicit none
  integer :: IYEAR
  integer :: KODE
  call DBSMIS5_CHECKED(IYEAR,KODE)
  return
end subroutine DBSMIS5

subroutine DBSMIS6(IYEAR,KODE)
  use DBSMISDM_MOD, only: DBSMIS6_CHECKED => DBSMIS6
  implicit none
  integer :: IYEAR
  integer :: KODE
  call DBSMIS6_CHECKED(IYEAR,KODE)
  return
end subroutine DBSMIS6
