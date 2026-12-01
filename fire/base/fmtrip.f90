!========================!
!   fire/base : fmtrip   !
!========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMTRIP_MOD's FMTRIP (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMTRIP(ITFN,I,WEIGHT)
  use FMTRIP_MOD, only: FMTRIP_CHECKED => FMTRIP
  implicit none
  integer :: ITFN
  integer :: I
  real :: WEIGHT
  call FMTRIP_CHECKED(ITFN,I,WEIGHT)
  return
end subroutine FMTRIP
