!=========================!
!   fire/vbase : fmburn   !
!=========================!
! FIRE-VBASE $Id$
! External compatibility wrapper for FMBURN_MOD's FMBURN (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMBURN(IYR,FMD,LNMOUT)
  use FMBURN_MOD, only: FMBURN_CHECKED => FMBURN
  implicit none
  integer :: IYR
  integer :: FMD
  logical :: LNMOUT
  call FMBURN_CHECKED(IYR,FMD,LNMOUT)
  return
end subroutine FMBURN
