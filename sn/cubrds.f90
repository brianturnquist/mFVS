!=========================================!
!   Initialize volume equation defaults   !
!=========================================!
! SN $Id$
! External compatibility wrapper for CUBRDS_SN_MOD's CUBRDS_SN (MOD12f). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine CUBRDS_SN()
  use CUBRDS_SN_MOD, only: CUBRDS_SN_CHECKED => CUBRDS_SN
  implicit none
  call CUBRDS_SN_CHECKED()
  return
end subroutine CUBRDS_SN
