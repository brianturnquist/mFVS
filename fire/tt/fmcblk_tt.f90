!======================!
!   fire/tt : fmcblk   !
!======================!
! FIRE-TT $Id$
! External compatibility wrapper for FMCBLK_TT_MOD's FMCBLK_TT (SP11 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine FMCBLK_TT()
  use FMCBLK_TT_MOD, only: FMCBLK_TT_CHECKED => FMCBLK_TT
  implicit none
  call FMCBLK_TT_CHECKED()
  return
end subroutine FMCBLK_TT
