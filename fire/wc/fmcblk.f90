!======================!
!   fire/wc : fmcblk   !
!======================!
! FIRE-WC $Id$
! External compatibility wrapper for FMCBLK_WC_MOD's FMCBLK_WC (SP11 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine FMCBLK_WC()
  use FMCBLK_WC_MOD, only: FMCBLK_WC_CHECKED => FMCBLK_WC
  implicit none
  call FMCBLK_WC_CHECKED()
  return
end subroutine FMCBLK_WC
