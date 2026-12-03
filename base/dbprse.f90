!==============================!
!   Parse debugging requests   !
!==============================!
! BASE $Id$
! External compatibility wrappers for DBPRSE_MOD's DBPRSE (MOD13a). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine DBPRSE(IREAD,RECORD,JOUT,ICYC,IRC)
  use DBPRSE_MOD, only: DBPRSE_CHECKED => DBPRSE
  implicit none
  integer :: IREAD
  character(len=*) :: RECORD
  integer :: JOUT
  integer :: ICYC
  integer :: IRC
  call DBPRSE_CHECKED(IREAD,RECORD,JOUT,ICYC,IRC)
  return
end subroutine DBPRSE
