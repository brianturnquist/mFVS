!========================!
!   fire/base : fmscut   !
!========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMSCUT_MOD's FMSCUT (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMSCUT(MXVOL,NR,NC,SSNG,DSNG,CTCRWN,TKCRWN)
  use FMSCUT_MOD, only: FMSCUT_CHECKED => FMSCUT
  implicit none
  include 'PRGPRM.f90'
  real :: MXVOL(NR,NC)
  integer :: NR
  integer :: NC
  real :: SSNG(MAXTRE)
  real :: DSNG(MAXTRE)
  real :: CTCRWN(MAXTRE)
  real :: TKCRWN(MAXTRE)
  call FMSCUT_CHECKED(MXVOL,NR,NC,SSNG,DSNG,CTCRWN,TKCRWN)
  return
end subroutine FMSCUT
