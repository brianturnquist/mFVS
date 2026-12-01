!=============================!
!   canada/newmist : dmslst   !
!=============================!
! CANADA-NEWMIST $Id$
! External compatibility wrapper for DMSLST_MOD's DMSLST (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine DMSLST(DMRCLS,N,SIND,SCD,SPTR,SLST)
  use DMSLST_MOD, only: DMSLST_CHECKED => DMSLST
  implicit none
  include 'PRGPRM.f90'
  include 'DMCOM.f90'
  integer :: DMRCLS
  integer :: N
  integer :: SIND(MAXTRE)
  real :: SCD(MAXTRE)
  integer :: SPTR(0:6)
  integer :: SLST(0:DSTLEN,INDX)
  call DMSLST_CHECKED(DMRCLS,N,SIND,SCD,SPTR,SLST)
  return
end subroutine DMSLST
