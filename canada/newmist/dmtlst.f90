!=============================!
!   canada/newmist : dmtlst   !
!=============================!
! CANADA-NEWMIST $Id$
! External compatibility wrapper for DMTLST_MOD's DMTLST (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine DMTLST(SP,TDMR,PTR,INDEX,P,TLST)
  use DMTLST_MOD, only: DMTLST_CHECKED => DMTLST
  implicit none
  include 'PRGPRM.f90'
  include 'DMCOM.f90'
  integer :: SP
  integer :: TDMR
  integer :: PTR(MAXSP,0:6,LST)
  integer :: INDEX(MAXTRE)
  real :: P(MAXTRE)
  integer :: TLST(0:MAXTRE)
  call DMTLST_CHECKED(SP,TDMR,PTR,INDEX,P,TLST)
  return
end subroutine DMTLST
