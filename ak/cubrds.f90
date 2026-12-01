!=========================================!
!   Initialize volume equation defaults   !
!=========================================!
! AK $Id$
! External compatibility wrapper for CUBRDS_AK_MOD's CUBRDS_AK (MOD12f). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine CUBRDS_AK()
  use CUBRDS_AK_MOD, only: CUBRDS_AK_CHECKED => CUBRDS_AK
  implicit none
  call CUBRDS_AK_CHECKED()
  return
end subroutine CUBRDS_AK
