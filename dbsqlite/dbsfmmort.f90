!==========================!
!   dbsqlite : dbsfmmort   !
!==========================!
! DBSQLITE $Id$
! External compatibility wrapper for DBSFMMORT_MOD's DBSFMMORT (MOD11e). It
! keeps the legacy external symbol and argument types for API clients and any
! caller not yet using the module.
subroutine DBSFMMORT(IYEAR,KILLED,TOTAL,BAKILL,VOKILL,KODE)
  use DBSFMMORT_MOD, only: DBSFMMORT_CHECKED => DBSFMMORT
  implicit none
  include 'PRGPRM.f90'
  integer :: MXSP1
  parameter (MXSP1 = MAXSP + 1)
  integer :: IYEAR,KODE
  real    :: KILLED(MXSP1,8),TOTAL(MXSP1,8),BAKILL(MXSP1),VOKILL(MXSP1)
  call DBSFMMORT_CHECKED(IYEAR,KILLED,TOTAL,BAKILL,VOKILL,KODE)
  return
end subroutine DBSFMMORT
