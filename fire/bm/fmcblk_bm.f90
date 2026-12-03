!======================!
!   fire/bm : fmcblk   !
!======================!
! FIRE-BM $Id$
! External compatibility wrapper for FMCBLK_BM_MOD's FMCBLK_BM (SP11 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine FMCBLK_BM()
  use FMCBLK_BM_MOD, only: FMCBLK_BM_CHECKED => FMCBLK_BM
  implicit none
  call FMCBLK_BM_CHECKED()
  return
end subroutine FMCBLK_BM
