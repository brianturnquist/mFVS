!==========================================!
!   Remove blanks from character strings   !
!==========================================!
! BASE $Id$
! External compatibility wrapper for UNBLNK_MOD's UNBLNK (MOD10a). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine UNBLNK(RECORD,IRLEN)
  use UNBLNK_MOD, only: UNBLNK_CHECKED => UNBLNK
  implicit none
  character(len=*) :: RECORD
  integer :: IRLEN
  call UNBLNK_CHECKED(RECORD,IRLEN)
  return
end subroutine UNBLNK
