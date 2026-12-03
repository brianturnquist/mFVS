!======================!
!   fire/ut : fmcblk   !
!======================!
! FIRE-UT $Id$
! External compatibility wrapper for FMCBLK_UT_MOD's FMCBLK_UT (SP11 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine FMCBLK_UT()
  use FMCBLK_UT_MOD, only: FMCBLK_UT_CHECKED => FMCBLK_UT
  implicit none
  call FMCBLK_UT_CHECKED()
  return
end subroutine FMCBLK_UT
