!===========================!
!   dbsqlite : dbsfmdwcov   !
!===========================!
! DBSQLITE $Id$
! External compatibility wrapper for DBSFMDWCOV_MOD's DBSFMDWCOV (MOD11e). It
! keeps the legacy external symbol and argument types for API clients and any
! caller not yet using the module.
subroutine DBSFMDWCOV(IYEAR,NPLT,VAR,VARDIM,KODE)
  use DBSFMDWCOV_MOD, only: DBSFMDWCOV_CHECKED => DBSFMDWCOV
  implicit none
  integer :: IYEAR,VARDIM,KODE
  character(len=26) :: NPLT
  real    :: VAR(VARDIM)
  call DBSFMDWCOV_CHECKED(IYEAR,NPLT,VAR,VARDIM,KODE)
  return
end subroutine DBSFMDWCOV
