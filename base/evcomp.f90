!===============================!
!   Compile event expressions   !
!===============================!
! BASE $Id$
! External compatibility wrapper for EVCOMP_MOD's EVCOMP (MOD11b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine EVCOMP(IRC,IREAD,JOSTND,RECORD,LDEBUG,IRECNT,LKECHO)
  use EVCOMP_MOD, only: EVCOMP_CHECKED => EVCOMP
  implicit none
  integer :: IRC,IREAD,JOSTND,IRECNT
  character(len=*) :: RECORD
  logical :: LDEBUG,LKECHO
  call EVCOMP_CHECKED(IRC,IREAD,JOSTND,RECORD,LDEBUG,IRECNT,LKECHO)
  return
end subroutine EVCOMP
