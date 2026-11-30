!===========================!
!   dbsqlite : dbsfmdwvol   !
!===========================!
! DBSQLITE $Id$
! External compatibility wrapper for DBSFMDWVOL_MOD's DBSFMDWVOL (MOD11e). It
! keeps the legacy external symbol and argument types for API clients and any
! caller not yet using the module.
subroutine DBSFMDWVOL(IYEAR,NPLT,VAR,VARDIM,KODE)
  use DBSFMDWVOL_MOD, only: DBSFMDWVOL_CHECKED => DBSFMDWVOL
  implicit none
  integer :: IYEAR,VARDIM,KODE
  character(len=26) :: NPLT
  real    :: VAR(VARDIM)
  call DBSFMDWVOL_CHECKED(IYEAR,NPLT,VAR,VARDIM,KODE)
  return
end subroutine DBSFMDWVOL
