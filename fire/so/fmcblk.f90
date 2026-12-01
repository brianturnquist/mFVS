!======================!
!   fire/so : fmcblk   !
!======================!
! FIRE-SO $Id$
! External compatibility wrapper for FMCBLK_SO_MOD's FMCBLK_SO (SP11 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine FMCBLK_SO()
  use FMCBLK_SO_MOD, only: FMCBLK_SO_CHECKED => FMCBLK_SO
  implicit none
  call FMCBLK_SO_CHECKED()
  return
end subroutine FMCBLK_SO
