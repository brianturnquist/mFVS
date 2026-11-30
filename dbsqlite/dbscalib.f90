!=========================!
!   dbsqlite : dbscalib   !
!=========================!
! DBSQLITE $Id$
! External compatibility wrapper for DBSCALIB_MOD's DBSCALIB (MOD11f). It
! keeps the legacy external symbol and argument types for API clients and any
! caller not yet using the module.
subroutine DBSCALIB(ICFROM,CORTEM,NUMCAL,STDRAT)
  use DBSCALIB_MOD, only: DBSCALIB_CHECKED => DBSCALIB
  implicit none
  include 'PRGPRM.f90'
  integer :: ICFROM,NUMCAL(MAXSP)
  real    :: CORTEM(MAXSP),STDRAT(MAXSP)
  call DBSCALIB_CHECKED(ICFROM,CORTEM,NUMCAL,STDRAT)
  return
end subroutine DBSCALIB
