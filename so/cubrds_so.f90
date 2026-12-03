!=========================================!
!   Initialize volume equation defaults   !
!=========================================!
! SO $Id$
! External compatibility wrapper for CUBRDS_SO_MOD's CUBRDS_SO (MOD12f). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine CUBRDS_SO()
  use CUBRDS_SO_MOD, only: CUBRDS_SO_CHECKED => CUBRDS_SO
  implicit none
  call CUBRDS_SO_CHECKED()
  return
end subroutine CUBRDS_SO
