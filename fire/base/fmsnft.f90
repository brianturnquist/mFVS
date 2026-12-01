!========================!
!   fire/base : fmsnft   !
!========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMSNFT_MOD's FMSNFT (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMSNFT(IFFEFT)
  use FMSNFT_MOD, only: FMSNFT_CHECKED => FMSNFT
  implicit none
  integer :: IFFEFT
  call FMSNFT_CHECKED(IFFEFT)
  return
end subroutine FMSNFT
