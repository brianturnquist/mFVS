!========================================!
!   Provide fertilizer extension stubs   !
!========================================!
! BASE $Id$
! External compatibility wrapper for EXFERT_STUB_MOD's EXFERT (SP08 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine EXFERT()
  use EXFERT_STUB_MOD, only: EXFERT_CHECKED => EXFERT
  implicit none
  call EXFERT_CHECKED()
  return
end subroutine EXFERT
