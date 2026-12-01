!========================!
!   fire/base : fmkill   !
!========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMKILL_MOD's FMKILL (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMKILL(ICALL)
  use FMKILL_MOD, only: FMKILL_CHECKED => FMKILL
  implicit none
  integer :: ICALL
  call FMKILL_CHECKED(ICALL)
  return
end subroutine FMKILL
