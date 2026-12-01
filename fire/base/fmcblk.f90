!======================!
!   fire/ie : fmcblk   !
!======================!
! FIRE-IE, KT, BC $Id$
! External compatibility wrapper for FMCBLK_BASE_MOD's FMCBLK_BASE (SP11 +
! MOD14). It keeps the legacy external symbol and argument types for any caller
! not using the module.
subroutine FMCBLK_BASE()
  use FMCBLK_BASE_MOD, only: FMCBLK_BASE_CHECKED => FMCBLK_BASE
  implicit none
  call FMCBLK_BASE_CHECKED()
  return
end subroutine FMCBLK_BASE
