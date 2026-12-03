!=========================================!
!   Initialize volume equation defaults   !
!=========================================!
! UT $Id$
! External compatibility wrapper for CUBRDS_UT_MOD's CUBRDS_UT (MOD12f). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine CUBRDS_UT()
  use CUBRDS_UT_MOD, only: CUBRDS_UT_CHECKED => CUBRDS_UT
  implicit none
  call CUBRDS_UT_CHECKED()
  return
end subroutine CUBRDS_UT
