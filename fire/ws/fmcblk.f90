!======================!
!   fire/ws : fmcblk   !
!======================!
! FIRE-WS $Id$
! External compatibility wrapper for FMCBLK_WS_MOD's FMCBLK_WS (SP11 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine FMCBLK_WS()
  use FMCBLK_WS_MOD, only: FMCBLK_WS_CHECKED => FMCBLK_WS
  implicit none
  call FMCBLK_WS_CHECKED()
  return
end subroutine FMCBLK_WS
