!======================!
!   fire/ne : fmcblk   !
!======================!
! FIRE-NE $Id$
! External compatibility wrapper for FMCBLK_NE_MOD's FMCBLK_NE (SP11 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine FMCBLK_NE()
  use FMCBLK_NE_MOD, only: FMCBLK_NE_CHECKED => FMCBLK_NE
  implicit none
  call FMCBLK_NE_CHECKED()
  return
end subroutine FMCBLK_NE
