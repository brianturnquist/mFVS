!=================================!
!   Stand visualization: SVSNAD   !
!=================================!
! BASE $Id$
! External compatibility wrappers for SVSNAD_MOD's SVSNAD (MOD13d). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine SVSNAD(IYEAR,ISNADD,NSNGS,ISWTCH)
  use SVSNAD_MOD, only: SVSNAD_CHECKED => SVSNAD
  implicit none
  include 'PRGPRM.f90'
  include 'FMPARM.f90'
  include 'FMCOM.f90'
  include 'SVDEAD.f90'
  include 'ARRAYS.f90'
  include 'PLOT.f90'
  include 'SVDATA.f90'
  include 'CONTRL.f90'
  integer :: IYEAR
  integer :: ISNADD(MXSVOB)
  integer :: NSNGS
  integer :: ISWTCH
  call SVSNAD_CHECKED(IYEAR,ISNADD,NSNGS,ISWTCH)
  return
end subroutine SVSNAD
