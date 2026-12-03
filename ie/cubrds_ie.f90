!=========================================!
!   Initialize volume equation defaults   !
!=========================================!
! IE $Id$
! External compatibility wrapper for CUBRDS_IE_MOD's CUBRDS_IE (MOD12f). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine CUBRDS_IE()
  use CUBRDS_IE_MOD, only: CUBRDS_IE_CHECKED => CUBRDS_IE
  implicit none
  call CUBRDS_IE_CHECKED()
  return
end subroutine CUBRDS_IE
