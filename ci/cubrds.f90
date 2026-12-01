!=========================================!
!   Initialize volume equation defaults   !
!=========================================!
! CI $Id$
! External compatibility wrapper for CUBRDS_CI_MOD's CUBRDS_CI (MOD12f). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine CUBRDS_CI()
  use CUBRDS_CI_MOD, only: CUBRDS_CI_CHECKED => CUBRDS_CI
  implicit none
  call CUBRDS_CI_CHECKED()
  return
end subroutine CUBRDS_CI
