!=========================================!
!   Initialize volume equation defaults   !
!=========================================!
! WC $Id$
! External compatibility wrapper for CUBRDS_WC_MOD's CUBRDS_WC (MOD12f). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine CUBRDS_WC()
  use CUBRDS_WC_MOD, only: CUBRDS_WC_CHECKED => CUBRDS_WC
  implicit none
  call CUBRDS_WC_CHECKED()
  return
end subroutine CUBRDS_WC
