!=================================!
!   Stand visualization: SVRMOV   !
!=================================!
! BASE $Id$
! External compatibility wrappers for SVRMOV_MOD's SVRMOV (MOD13d). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SVRMOV(REMOVE,ISWTCH,SSNG,DSNG,CTCRWN,ICURYEAR)
  use SVRMOV_MOD, only: SVRMOV_CHECKED => SVRMOV
  implicit none
  include 'PRGPRM.f90'
  include 'ARRAYS.f90'
  include 'CONTRL.f90'
  include 'SVDATA.f90'
  include 'PLOT.f90'
  include 'SVDEAD.f90'
  include 'METRIC.f90'
  real :: REMOVE(MAXTRE)
  integer :: ISWTCH
  real :: SSNG(*)
  real :: DSNG(*)
  real :: CTCRWN(*)
  integer :: ICURYEAR
  call SVRMOV_CHECKED(REMOVE,ISWTCH,SSNG,DSNG,CTCRWN,ICURYEAR)
  return
end subroutine SVRMOV
