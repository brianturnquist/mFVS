!=================!
!   so : adjmai   !
!=================!
! SO $Id$
! External compatibility wrapper for ADJMAI_MOD's ADJMAI (MOD12f). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
function ADJMAI(INSPEC,SINDEX,POINTS,IERROR)
  use ADJMAI_MOD, only: ADJMAI_CHECKED => ADJMAI
  implicit none
  integer :: INSPEC
  real :: SINDEX
  real :: POINTS
  integer :: IERROR
  real :: ADJMAI
  ADJMAI = ADJMAI_CHECKED(INSPEC,SINDEX,POINTS,IERROR)
  return
end function ADJMAI
