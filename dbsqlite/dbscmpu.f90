!========================!
!   dbsqlite : dbscmpu   !
!========================!
! DBSQLITE $Id$
! External compatibility wrappers for DBSCMPU_MOD's DBSCMPU and INSERTCMPU
! (MOD11f). They keep the legacy external symbols and argument types for API
! clients and any caller not yet using the module.
subroutine DBSCMPU
  use DBSCMPU_MOD, only: DBSCMPU_CHECKED => DBSCMPU
  implicit none
  call DBSCMPU_CHECKED
  return
end subroutine DBSCMPU

subroutine INSERTCMPU(IOUTDBREF,KWINSRT,CURVAL,THISYR,STANDID,CASEID,NSRTNUM)
  use DBSCMPU_MOD, only: INSERTCMPU_CHECKED => INSERTCMPU
  implicit none
  integer :: IOUTDBREF,THISYR,NSRTNUM
  character(LEN = 8) :: KWINSRT(NSRTNUM)
  double precision :: CURVAL(NSRTNUM)
  character(LEN = 26) :: STANDID
  character(LEN = 36) :: CASEID
  call INSERTCMPU_CHECKED(IOUTDBREF,KWINSRT,CURVAL,THISYR,STANDID,CASEID,NSRTNUM)
  return
end subroutine INSERTCMPU
