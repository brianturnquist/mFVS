!=======================================!
!   Provide mistletoe extension stubs   !
!=======================================!
! BASE $Id$
! External compatibility wrapper for EXMIST_STUB_MOD's EXMIST (SP08 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine EXMIST()
  use EXMIST_STUB_MOD, only: EXMIST_CHECKED => EXMIST
  implicit none
  call EXMIST_CHECKED()
  return
end subroutine EXMIST
