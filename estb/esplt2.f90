!===================!
!   estb : esplt2   !
!===================!
! ESTB $Id$
! External compatibility wrapper for ESPLT2_MOD's ESPLT2 (SP09 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine ESPLT2(IPTKNT)
  use ESPLT2_MOD, only: ESPLT2_CHECKED => ESPLT2
  implicit none
  integer :: IPTKNT
  call ESPLT2_CHECKED(IPTKNT)
  return
end subroutine ESPLT2
