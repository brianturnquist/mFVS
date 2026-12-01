!=====================!
!   fire/ci : fmcba   !
!=====================!
! FIRE-CI $Id$
! External compatibility wrappers for FMCBA_CI_MOD's CIPVG and CIS9B (SP11 +
! MOD14). They keep the legacy external symbol and argument types for any
! caller not using the module.
subroutine CIPVG(PVG)
  use FMCBA_CI_MOD, only: CIPVG_CHECKED => CIPVG
  implicit none
  integer :: PVG
  call CIPVG_CHECKED(PVG)
  return
end subroutine CIPVG

subroutine CIS9B(S9B)
  use FMCBA_CI_MOD, only: CIS9B_CHECKED => CIS9B
  implicit none
  integer :: S9B
  call CIS9B_CHECKED(S9B)
  return
end subroutine CIS9B
