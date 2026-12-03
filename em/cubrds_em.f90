!=========================================!
!   Initialize volume equation defaults   !
!=========================================!
! EM $Id$
! External compatibility wrapper for CUBRDS_EM_MOD's CUBRDS_EM (MOD12f). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine CUBRDS_EM()
  use CUBRDS_EM_MOD, only: CUBRDS_EM_CHECKED => CUBRDS_EM
  implicit none
  call CUBRDS_EM_CHECKED()
  return
end subroutine CUBRDS_EM
