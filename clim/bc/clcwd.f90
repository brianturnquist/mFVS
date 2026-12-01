!=====================!
!   clim/bc : clcwd   !
!=====================!
! CLIM-BC $Id$
  ! Variables
! External compatibility wrapper for CLCWD_MOD's CLCWD (SP08 + MOD14). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
function CLCWD(Q10,REF)
  use CLCWD_MOD, only: CLCWD_CHECKED => CLCWD
  implicit none
  real :: Q10
  real :: REF
  real :: CLCWD
  CLCWD = CLCWD_CHECKED(Q10,REF)
  return
end function CLCWD
