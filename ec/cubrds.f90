!=========================================!
!   Initialize volume equation defaults   !
!=========================================!
! EC $Id$
! External compatibility wrapper for CUBRDS_EC_MOD's CUBRDS_EC (MOD12f). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine CUBRDS_EC()
  use CUBRDS_EC_MOD, only: CUBRDS_EC_CHECKED => CUBRDS_EC
  implicit none
  call CUBRDS_EC_CHECKED()
  return
end subroutine CUBRDS_EC
