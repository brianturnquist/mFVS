!=====================!
!   fire/ec : fmcba   !
!=====================!
! FIRE-EC $Id$
! External compatibility wrapper for FMCBA_EC_MOD's ECMOIST (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine ECMOIST(IMD)
  use FMCBA_EC_MOD, only: ECMOIST_CHECKED => ECMOIST
  implicit none
  integer :: IMD
  call ECMOIST_CHECKED(IMD)
  return
end subroutine ECMOIST
