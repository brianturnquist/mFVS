!=================!
!   rd : rdranp   !
!=================!
! RD $Id$
  ! Variables
! External compatibility wrapper for RDRANP_MOD's RDRANP (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
function RDRANP(PROP)
  use RDRANP_MOD, only: RDRANP_CHECKED => RDRANP
  implicit none
  real :: PROP
  real :: RDRANP
  RDRANP = RDRANP_CHECKED(PROP)
  return
end function RDRANP
