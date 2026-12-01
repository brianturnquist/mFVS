!=======================!
!   fire/ws : fmshrub   !
!=======================!
! FIRE-WS $Id$
! External compatibility wrapper for FMSHRUB_MOD's FMSHRUB (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMSHRUB(IYR,FMD)
  use FMSHRUB_MOD, only: FMSHRUB_CHECKED => FMSHRUB
  implicit none
  integer :: IYR
  integer :: FMD
  call FMSHRUB_CHECKED(IYR,FMD)
  return
end subroutine FMSHRUB
