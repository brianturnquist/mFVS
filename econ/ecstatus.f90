!=====================!
!   econ : ecstatus   !
!=====================!
! ECON $Id$
! External compatibility wrapper for ECSTATUS_ECON_MOD's SETPRETENDSTATUS (SP08
! + MOD14). It keeps the legacy external symbol and argument types for any
! caller not using the module.
subroutine SETPRETENDSTATUS()
  use ECSTATUS_ECON_MOD, only: SETPRETENDSTATUS_CHECKED => SETPRETENDSTATUS
  implicit none
  call SETPRETENDSTATUS_CHECKED()
  return
end subroutine SETPRETENDSTATUS
