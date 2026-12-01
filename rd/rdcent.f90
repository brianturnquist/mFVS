!=================!
!   rd : rdcent   !
!=================!
! RD $Id$
! External compatibility wrapper for RDCENT_MOD's RDCENT (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDCENT(PROBIN,PCENTS,NCENTS,PROBD,SAREA,IRFLAG,NNCENT,PISIZE,PAREA,IRRSP)
  use RDCENT_MOD, only: RDCENT_CHECKED => RDCENT
  implicit none
  include 'PRGPRM.f90'
  include 'RDPARM.f90'
  real :: PROBIN(ITOTRR,2,5)
  real :: PCENTS(ITOTRR,100,3)
  integer :: NCENTS(ITOTRR)
  real :: PROBD(ITOTRR,2,5)
  real :: SAREA
  integer :: IRFLAG
  integer :: NNCENT
  real :: PISIZE(ITOTRR)
  real :: PAREA(ITOTRR)
  integer :: IRRSP
  call RDCENT_CHECKED(PROBIN,PCENTS,NCENTS,PROBD,SAREA,IRFLAG,NNCENT,PISIZE,PAREA,IRRSP)
  return
end subroutine RDCENT
