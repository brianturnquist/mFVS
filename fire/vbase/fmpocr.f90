!=========================!
!   fire/vbase : fmpocr   !
!=========================!
! FIRE-VBASE $Id$
! External compatibility wrapper for FMPOCR_MOD's FMPOCR (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMPOCR(IYR,ICALL)
  use FMPOCR_MOD, only: FMPOCR_CHECKED => FMPOCR
  implicit none
  integer :: IYR
  integer :: ICALL
  call FMPOCR_CHECKED(IYR,ICALL)
  return
end subroutine FMPOCR
