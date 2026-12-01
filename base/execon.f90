!======================================!
!   Provide economic extension stubs   !
!======================================!
! BASE $Id$
! External compatibility wrapper for EXECON_STUB_MOD's EXECON (SP08 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine EXECON()
  use EXECON_STUB_MOD, only: EXECON_CHECKED => EXECON
  implicit none
  call EXECON_CHECKED()
  return
end subroutine EXECON
