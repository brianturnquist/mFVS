!=========================================!
!   Initialize volume equation defaults   !
!=========================================!
! CS $Id$
! External compatibility wrapper for CUBRDS_CS_MOD's CUBRDS_CS (MOD12f). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine CUBRDS_CS()
  use CUBRDS_CS_MOD, only: CUBRDS_CS_CHECKED => CUBRDS_CS
  implicit none
  call CUBRDS_CS_CHECKED()
  return
end subroutine CUBRDS_CS
