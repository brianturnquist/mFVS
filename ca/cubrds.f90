!=========================================!
!   Initialize volume equation defaults   !
!=========================================!
! CA $Id$
! External compatibility wrapper for CUBRDS_CA_MOD's CUBRDS_CA (MOD12f). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine CUBRDS_CA()
  use CUBRDS_CA_MOD, only: CUBRDS_CA_CHECKED => CUBRDS_CA
  implicit none
  call CUBRDS_CA_CHECKED()
  return
end subroutine CUBRDS_CA
