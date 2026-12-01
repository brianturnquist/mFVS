!========================!
!   fire/base : fmsdit   !
!========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMSDIT_MOD's FMSDIT (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMSDIT()
  use FMSDIT_MOD, only: FMSDIT_CHECKED => FMSDIT
  implicit none
  call FMSDIT_CHECKED()
  return
end subroutine FMSDIT
