!========================!
!   fire/base : fmhide   !
!========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMHIDE_MOD's FMHIDE (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMHIDE(ISTD,IYR)
  use FMHIDE_MOD, only: FMHIDE_CHECKED => FMHIDE
  implicit none
  integer :: ISTD
  integer :: IYR
  call FMHIDE_CHECKED(ISTD,IYR)
  return
end subroutine FMHIDE
