!=================!
!   kt : smhtrg   !
!=================!
! KT $Id$
! External compatibility wrapper for SMHTRG_MOD's SMHTRG (MOD12f). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine SMHTRG(ISPFL,DEBUG,HTKEEP)
  use SMHTRG_MOD, only: SMHTRG_CHECKED => SMHTRG
  implicit none
  include 'PRGPRM.f90'
  integer :: ISPFL(MAXSP)
  logical :: DEBUG
  real :: HTKEEP(MAXTRE)
  call SMHTRG_CHECKED(ISPFL,DEBUG,HTKEEP)
  return
end subroutine SMHTRG
