!======================!
!   fire/ak : fmcblk   !
!======================!
! FIRE-AK $Id$
! External compatibility wrapper for FMCBLK_AK_MOD's FMCBLK_AK (SP11 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine FMCBLK_AK()
  use FMCBLK_AK_MOD, only: FMCBLK_AK_CHECKED => FMCBLK_AK
  implicit none
  call FMCBLK_AK_CHECKED()
  return
end subroutine FMCBLK_AK
