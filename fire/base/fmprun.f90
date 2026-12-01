!========================!
!   fire/base : fmprun   !
!========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMPRUN_MOD's FMPRUN (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMPRUN(CTCRWN)
  use FMPRUN_MOD, only: FMPRUN_CHECKED => FMPRUN
  implicit none
  include 'PRGPRM.f90'
  real :: CTCRWN(MAXTRE)
  call FMPRUN_CHECKED(CTCRWN)
  return
end subroutine FMPRUN
