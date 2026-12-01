!=====================================!
!   Provide Organon extension stubs   !
!=====================================!
! BASE $Id$
! External compatibility wrapper for EXORGANON_STUB_MOD's EXORGANON (SP08 +
! MOD14). It keeps the legacy external symbol and argument types for any caller
! not using the module.
subroutine EXORGANON()
  use EXORGANON_STUB_MOD, only: EXORGANON_CHECKED => EXORGANON
  implicit none
  call EXORGANON_CHECKED()
  return
end subroutine EXORGANON
