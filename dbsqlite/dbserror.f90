!=========================!
!   dbsqlite : dbserror   !
!=========================!
! External compatibility wrapper for DBSERROR_MOD's DBSERROR (MOD11d). It
! keeps the legacy external symbol and argument types for API clients and any
! caller not yet using the module.
subroutine DBSERROR(NPLT,CMSG)
  use DBSERROR_MOD, only: DBSERROR_CHECKED => DBSERROR
  implicit none
  character(len=*) :: NPLT,CMSG
  call DBSERROR_CHECKED(NPLT,CMSG)
  return
end subroutine DBSERROR
