!=======================================!
!   Handle unused habitat type inputs   !
!=======================================!
! CANADA-BC $Id$
! External compatibility wrapper for HABTYP_BC_MOD's LOCASE (MOD12 + SP10). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine LOCASE(C)
  use HABTYP_BC_MOD, only: LOCASE_CHECKED => LOCASE
  implicit none
  character(len=1) :: C
  call LOCASE_CHECKED(C)
  return
end subroutine LOCASE
