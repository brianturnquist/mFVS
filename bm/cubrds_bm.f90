!=========================================!
!   Initialize volume equation defaults   !
!=========================================!
! BM $Id$
! External compatibility wrapper for CUBRDS_BM_MOD's CUBRDS_BM (MOD12f). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine CUBRDS_BM()
  use CUBRDS_BM_MOD, only: CUBRDS_BM_CHECKED => CUBRDS_BM
  implicit none
  call CUBRDS_BM_CHECKED()
  return
end subroutine CUBRDS_BM
