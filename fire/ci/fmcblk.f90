!======================!
!   fire/ci : fmcblk   !
!======================!
! FIRE-CI $Id$
! External compatibility wrapper for FMCBLK_CI_MOD's FMCBLK_CI (SP11 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine FMCBLK_CI()
  use FMCBLK_CI_MOD, only: FMCBLK_CI_CHECKED => FMCBLK_CI
  implicit none
  call FMCBLK_CI_CHECKED()
  return
end subroutine FMCBLK_CI
