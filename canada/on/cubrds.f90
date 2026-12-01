!=========================================!
!   Initialize volume equation defaults   !
!=========================================!
! CANADA-ON $Id$
! External compatibility wrapper for CUBRDS_ON_MOD's CUBRDS_ON (MOD12f). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine CUBRDS_ON()
  use CUBRDS_ON_MOD, only: CUBRDS_ON_CHECKED => CUBRDS_ON
  implicit none
  call CUBRDS_ON_CHECKED()
  return
end subroutine CUBRDS_ON
