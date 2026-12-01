!========================!
!   fire/base : fmcadd   !
!========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMCADD_MOD's FMCADD (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMCADD()
  use FMCADD_MOD, only: FMCADD_CHECKED => FMCADD
  implicit none
  call FMCADD_CHECKED()
  return
end subroutine FMCADD
