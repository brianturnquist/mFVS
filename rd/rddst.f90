!================!
!   rd : rddst   !
!================!
! RD $Id$
! External compatibility wrapper for RDDST_MOD's RDDST (SP08 + MOD14). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine RDDST(N,RATTR,PCTWK,ODBH,INDX)
  use RDDST_MOD, only: RDDST_CHECKED => RDDST
  implicit none
  include 'PRGPRM.f90'
  include 'RDPARM.f90'
  integer :: N
  real :: RATTR(7)
  real :: PCTWK(IRRTRE)
  real :: ODBH(IRRTRE)
  integer :: INDX(IRRTRE)
  call RDDST_CHECKED(N,RATTR,PCTWK,ODBH,INDX)
  return
end subroutine RDDST
