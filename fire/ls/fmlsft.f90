!======================!
!   fire/ls : fmlsft   !
!======================!
! FIRE-LS $Id$
! External compatibility wrapper for FMLSFT_MOD's FMLSFT (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMLSFT(IFFEFT)
  use FMLSFT_MOD, only: FMLSFT_CHECKED => FMLSFT
  implicit none
  integer :: IFFEFT
  call FMLSFT_CHECKED(IFFEFT)
  return
end subroutine FMLSFT
