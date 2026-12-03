!=========================================!
!   Initialize volume equation defaults   !
!=========================================!
! NC $Id$
! External compatibility wrapper for CUBRDS_NC_MOD's CUBRDS_NC (MOD12f). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine CUBRDS_NC()
  use CUBRDS_NC_MOD, only: CUBRDS_NC_CHECKED => CUBRDS_NC
  implicit none
  call CUBRDS_NC_CHECKED()
  return
end subroutine CUBRDS_NC
