!======================!
!   fire/op : fmcblk   !
!======================!
! FIRE-OP $Id$
! External compatibility wrapper for FMCBLK_OP_MOD's FMCBLK_OP (SP11 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine FMCBLK_OP()
  use FMCBLK_OP_MOD, only: FMCBLK_OP_CHECKED => FMCBLK_OP
  implicit none
  call FMCBLK_OP_CHECKED()
  return
end subroutine FMCBLK_OP
