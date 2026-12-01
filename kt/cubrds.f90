!=========================================!
!   Initialize volume equation defaults   !
!=========================================!
! KT $Id$
! External compatibility wrapper for CUBRDS_KT_MOD's CUBRDS_KT (MOD12f). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine CUBRDS_KT()
  use CUBRDS_KT_MOD, only: CUBRDS_KT_CHECKED => CUBRDS_KT
  implicit none
  call CUBRDS_KT_CHECKED()
  return
end subroutine CUBRDS_KT
