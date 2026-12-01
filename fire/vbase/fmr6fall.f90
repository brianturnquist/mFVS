!===========================!
!   fire/vbase : fmr6fall   !
!===========================!
! FIRE-VBASE $Id$
! External compatibility wrapper for FMR6FALL_MOD's FMR6FALL (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMR6FALL(KSP,SML,JADJ,X)
  use FMR6FALL_MOD, only: FMR6FALL_CHECKED => FMR6FALL
  implicit none
  integer :: KSP
  integer :: SML
  integer :: JADJ
  real :: X
  call FMR6FALL_CHECKED(KSP,SML,JADJ,X)
  return
end subroutine FMR6FALL
