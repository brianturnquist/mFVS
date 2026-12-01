!=========================================!
!   Initialize volume equation defaults   !
!=========================================!
! WS $Id$
! External compatibility wrapper for CUBRDS_WS_MOD's CUBRDS_WS (MOD12f). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine CUBRDS_WS()
  use CUBRDS_WS_MOD, only: CUBRDS_WS_CHECKED => CUBRDS_WS
  implicit none
  call CUBRDS_WS_CHECKED()
  return
end subroutine CUBRDS_WS
