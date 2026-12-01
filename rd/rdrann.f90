!=================!
!   rd : rdrann   !
!=================!
! RD $Id$
  ! Variables
! External compatibility wrapper for RDRANN_MOD's RDRANN (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
function RDRANN(J)
  use RDRANN_MOD, only: RDRANN_CHECKED => RDRANN
  implicit none
  integer :: J
  real :: RDRANN
  RDRANN = RDRANN_CHECKED(J)
  return
end function RDRANN
