!=================================!
!   Stand visualization: SVCUTS   !
!=================================!
! BASE $Id$
! External compatibility wrappers for SVCUTS_MOD's SVCUTS (MOD13d). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SVCUTS(IVAC,SSNG,DSNG,CTCRWN)
  use SVCUTS_MOD, only: SVCUTS_CHECKED => SVCUTS
  implicit none
  integer :: IVAC
  real :: SSNG(*)
  real :: DSNG(*)
  real :: CTCRWN(*)
  call SVCUTS_CHECKED(IVAC,SSNG,DSNG,CTCRWN)
  return
end subroutine SVCUTS
