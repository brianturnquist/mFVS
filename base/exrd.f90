!==========================================!
!   Provide root disease extension stubs   !
!==========================================!
! BASE $Id$
! External compatibility wrapper for EXRD_STUB_MOD's EXRD (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine EXRD()
  use EXRD_STUB_MOD, only: EXRD_CHECKED => EXRD
  implicit none
  call EXRD_CHECKED()
  return
end subroutine EXRD
