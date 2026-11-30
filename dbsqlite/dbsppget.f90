!=========================!
!   dbsqlite : dbsppget   !
!=========================!
! DBSQLITE $Id$
! External compatibility wrappers for DBSPPGET_MOD's DBSPPGET and DBSCHGET
! (MOD11d). They keep the legacy external symbols and argument types for API
! clients and any caller not yet using the module.
subroutine DBSPPGET(WK3,IPNT,ILIMIT)
  use DBSPPGET_MOD, only: DBSPPGET_CHECKED => DBSPPGET
  implicit none
  real    :: WK3(*)
  integer :: IPNT,ILIMIT
  call DBSPPGET_CHECKED(WK3,IPNT,ILIMIT)
  return
end subroutine DBSPPGET

subroutine DBSCHGET(CBUFF,IPNT,LNCBUF)
  use DBSPPGET_MOD, only: DBSCHGET_CHECKED => DBSCHGET
  implicit none
  character(len=1) :: CBUFF(LNCBUF)
  integer :: IPNT,LNCBUF
  call DBSCHGET_CHECKED(CBUFF,IPNT,LNCBUF)
  return
end subroutine DBSCHGET
