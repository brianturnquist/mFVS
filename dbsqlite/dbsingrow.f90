!==========================!
!   dbsqlite : dbsingrow   !
!==========================!
! DBSQLITE $Id$
! External compatibility wrapper for DBSINGROW_MOD's DBSINGROW (MOD11g). It
! keeps the legacy external symbol and argument types for API clients and any
! caller not yet using the module.
subroutine DBSINGROW(IYEAR,INGROW,CSP,TPAIN)
  use DBSINGROW_MOD, only: DBSINGROW_CHECKED => DBSINGROW
  implicit none
  integer :: IYEAR
  real    :: INGROW,TPAIN
  character(len=2) :: CSP
  call DBSINGROW_CHECKED(IYEAR,INGROW,CSP,TPAIN)
  return
end subroutine DBSINGROW
