!=========================================!
!   Initialize volume equation defaults   !
!=========================================!
! LS $Id$
! External compatibility wrapper for CUBRDS_LS_MOD's CUBRDS_LS (MOD12f). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine CUBRDS_LS()
  use CUBRDS_LS_MOD, only: CUBRDS_LS_CHECKED => CUBRDS_LS
  implicit none
  call CUBRDS_LS_CHECKED()
  return
end subroutine CUBRDS_LS
