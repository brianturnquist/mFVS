!==========================!
!   fire/vbase : fmsnght   !
!==========================!
! FIRE-VBASE $Id$
! External compatibility wrapper for FMSNGHT_MOD's FMSNGHT (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMSNGHT(VAR,KSP,HTD,HTCURR,IHRD,HTSNEW)
  use FMSNGHT_MOD, only: FMSNGHT_CHECKED => FMSNGHT
  implicit none
  character(len=2) :: VAR
  integer :: KSP
  real :: HTD
  real :: HTCURR
  integer :: IHRD
  real :: HTSNEW
  call FMSNGHT_CHECKED(VAR,KSP,HTD,HTCURR,IHRD,HTSNEW)
  return
end subroutine FMSNGHT
