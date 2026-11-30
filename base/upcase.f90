!==================================!
!   Convert strings to uppercase   !
!==================================!
! BASE $Id$
! External compatibility wrapper for UPCASE_MOD's UPCASE (MOD10a). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine UPCASE(C)
  use UPCASE_MOD, only: UPCASE_CHECKED => UPCASE
  implicit none
  character(len=1) :: C
  call UPCASE_CHECKED(C)
  return
end subroutine UPCASE
