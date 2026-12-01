!=============================!
!   canada/newmist : dmfdns   !
!=============================!
! CANADA-NEWMIST $Id$
! External compatibility wrapper for DMFDNS_MOD's DMFDNS (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine DMFDNS(SP,PTR,INDEX,P,D)
  use DMFDNS_MOD, only: DMFDNS_CHECKED => DMFDNS
  implicit none
  include 'PRGPRM.f90'
  include 'DMCOM.f90'
  integer :: SP
  integer :: PTR(MAXSP,0:6,LST)
  integer :: INDEX(MAXTRE)
  real :: P(MAXTRE)
  real :: D(0:6)
  call DMFDNS_CHECKED(SP,PTR,INDEX,P,D)
  return
end subroutine DMFDNS
