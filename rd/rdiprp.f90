!=================!
!   rd : rdiprp   !
!=================!
! RD $Id$
! External compatibility wrapper for RDIPRP_MOD's RDIPRP (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDIPRP(PROPN,NOPLOT,PRAN)
  use RDIPRP_MOD, only: RDIPRP_CHECKED => RDIPRP
  implicit none
  include 'PRGPRM.f90'
  include 'RDPARM.f90'
  real :: PROPN(MAXTRE)
  integer :: NOPLOT
  real :: PRAN(ITOTRR)
  call RDIPRP_CHECKED(PROPN,NOPLOT,PRAN)
  return
end subroutine RDIPRP
