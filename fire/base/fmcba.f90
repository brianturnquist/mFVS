!=======================!
!   fire/base : fmcba   !
!=======================!
! FIRE-IE, KT, BC $Id$
! External compatibility wrapper for FMCBA_BASE_MOD's NIFMHAB (SP11 + MOD14).
! It keeps the legacy external symbol and argument types for any caller not
! using the module.
subroutine NIFMHAB(IHB)
  use FMCBA_BASE_MOD, only: NIFMHAB_CHECKED => NIFMHAB
  implicit none
  integer :: IHB
  call NIFMHAB_CHECKED(IHB)
  return
end subroutine NIFMHAB
