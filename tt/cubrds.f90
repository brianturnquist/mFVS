!=========================================!
!   Initialize volume equation defaults   !
!=========================================!
! TT $Id$
! External compatibility wrapper for CUBRDS_TT_MOD's CUBRDS_TT (MOD12f). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine CUBRDS_TT()
  use CUBRDS_TT_MOD, only: CUBRDS_TT_CHECKED => CUBRDS_TT
  implicit none
  call CUBRDS_TT_CHECKED()
  return
end subroutine CUBRDS_TT
