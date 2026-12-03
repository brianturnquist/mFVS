!=================================!
!   Stand visualization: SVCDBH   !
!=================================!
! BASE $Id$
! External compatibility wrappers for SVCDBH_MOD's SVCDBH (MOD13d). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SVCDBH(REMOV,IST)
  use SVCDBH_MOD, only: SVCDBH_CHECKED => SVCDBH
  implicit none
  include 'PRGPRM.f90'
  include 'ARRAYS.f90'
  include 'CONTRL.f90'
  include 'SVDATA.f90'
  include 'PLOT.f90'
  real :: REMOV(MAXTRE)
  integer :: IST
  call SVCDBH_CHECKED(REMOV,IST)
  return
end subroutine SVCDBH
