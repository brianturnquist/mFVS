!========================!
!   fire/base : fmmain   !
!========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMMAIN_MOD's FMMAIN (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMMAIN()
  use FMMAIN_MOD, only: FMMAIN_CHECKED => FMMAIN
  implicit none
  call FMMAIN_CHECKED()
  return
end subroutine FMMAIN
