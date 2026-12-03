!======================!
!   fire/ls : fmcblk   !
!======================!
! FIRE-LS $Id$
! External compatibility wrapper for FMCBLK_LS_MOD's FMCBLK_LS (SP11 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine FMCBLK_LS()
  use FMCBLK_LS_MOD, only: FMCBLK_LS_CHECKED => FMCBLK_LS
  implicit none
  call FMCBLK_LS_CHECKED()
  return
end subroutine FMCBLK_LS
