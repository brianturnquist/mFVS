!=====================================!
!   Provide climate extension stubs   !
!=====================================!
! BASE $Id$
! External compatibility wrapper for EXCLIM_STUB_MOD's EXCLIM (SP08 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine EXCLIM()
  use EXCLIM_STUB_MOD, only: EXCLIM_CHECKED => EXCLIM
  implicit none
  call EXCLIM_CHECKED()
  return
end subroutine EXCLIM
