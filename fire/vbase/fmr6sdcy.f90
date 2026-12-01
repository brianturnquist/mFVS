!===========================!
!   fire/vbase : fmr6sdcy   !
!===========================!
! FIRE-VBASE $Id$
! External compatibility wrapper for FMR6SDCY_MOD's FMR6SDCY (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMR6SDCY(KSP,DBH,X,Y,SML)
  use FMR6SDCY_MOD, only: FMR6SDCY_CHECKED => FMR6SDCY
  implicit none
  integer :: KSP
  real :: DBH
  integer :: X
  integer :: Y
  integer :: SML
  call FMR6SDCY_CHECKED(KSP,DBH,X,Y,SML)
  return
end subroutine FMR6SDCY
