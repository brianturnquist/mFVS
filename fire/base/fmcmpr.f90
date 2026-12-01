!========================!
!   fire/base : fmcmpr   !
!========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMCMPR_MOD's FMCMPR (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMCMPR(NCLAS)
  use FMCMPR_MOD, only: FMCMPR_CHECKED => FMCMPR
  implicit none
  integer :: NCLAS
  call FMCMPR_CHECKED(NCLAS)
  return
end subroutine FMCMPR
