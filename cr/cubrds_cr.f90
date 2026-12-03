!=========================================!
!   Initialize volume equation defaults   !
!=========================================!
! CR $Id$
! External compatibility wrapper for CUBRDS_CR_MOD's CUBRDS_CR (MOD12f). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine CUBRDS_CR()
  use CUBRDS_CR_MOD, only: CUBRDS_CR_CHECKED => CUBRDS_CR
  implicit none
  call CUBRDS_CR_CHECKED()
  return
end subroutine CUBRDS_CR
