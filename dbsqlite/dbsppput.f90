!=========================!
!   dbsqlite : dbsppput   !
!=========================!
! DBSQLITE $Id$
! External compatibility wrappers for DBSPPPUT_MOD's DBSPPPUT and DBSCHPUT
! (MOD11d). They keep the legacy external symbols and argument types for API
! clients and any caller not yet using the module.
subroutine DBSPPPUT(WK3,IPNT,ILIMIT)
  use DBSPPPUT_MOD, only: DBSPPPUT_CHECKED => DBSPPPUT
  implicit none
  real    :: WK3(*)
  integer :: IPNT,ILIMIT
  call DBSPPPUT_CHECKED(WK3,IPNT,ILIMIT)
  return
end subroutine DBSPPPUT

subroutine DBSCHPUT(CBUFF,IPNT,LNCBUF)
  use DBSPPPUT_MOD, only: DBSCHPUT_CHECKED => DBSCHPUT
  implicit none
  character(len=1) :: CBUFF(LNCBUF)
  integer :: IPNT,LNCBUF
  call DBSCHPUT_CHECKED(CBUFF,IPNT,LNCBUF)
  return
end subroutine DBSCHPUT
