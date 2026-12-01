!=========================!
!   fire/base : fmsvout   !
!=========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMSVOUT_MOD's FMSVOUT (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMSVOUT(IYEAR,FLMHTIN,IFTYP)
  use FMSVOUT_MOD, only: FMSVOUT_CHECKED => FMSVOUT
  implicit none
  integer :: IYEAR
  real :: FLMHTIN
  integer :: IFTYP
  call FMSVOUT_CHECKED(IYEAR,FLMHTIN,IFTYP)
  return
end subroutine FMSVOUT
