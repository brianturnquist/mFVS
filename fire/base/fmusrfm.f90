!=========================!
!   fire/base : fmusrfm   !
!=========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMUSRFM_MOD's FMUSRFM (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMUSRFM(IYR,FMD)
  use FMUSRFM_MOD, only: FMUSRFM_CHECKED => FMUSRFM
  implicit none
  integer :: IYR
  integer :: FMD
  call FMUSRFM_CHECKED(IYR,FMD)
  return
end subroutine FMUSRFM
