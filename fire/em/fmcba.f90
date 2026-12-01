!=====================!
!   fire/em : fmcba   !
!=====================!
! FIRE-EM $Id$
! External compatibility wrapper for FMCBA_EM_MOD's EMMD (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine EMMD(M1,M2)
  use FMCBA_EM_MOD, only: EMMD_CHECKED => EMMD
  implicit none
  integer :: M1
  integer :: M2
  call EMMD_CHECKED(M1,M2)
  return
end subroutine EMMD
