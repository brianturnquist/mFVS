!=========================================!
!   Initialize volume equation defaults   !
!=========================================!
! NE $Id$
! External compatibility wrapper for CUBRDS_NE_MOD's CUBRDS_NE (MOD12f). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine CUBRDS_NE()
  use CUBRDS_NE_MOD, only: CUBRDS_NE_CHECKED => CUBRDS_NE
  implicit none
  call CUBRDS_NE_CHECKED()
  return
end subroutine CUBRDS_NE
