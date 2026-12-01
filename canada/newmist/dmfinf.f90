!=============================!
!   canada/newmist : dmfinf   !
!=============================!
! CANADA-NEWMIST $Id$
! External compatibility wrapper for DMFINF_MOD's DMFINF (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine DMFINF(PTR,INDEX)
  use DMFINF_MOD, only: DMFINF_CHECKED => DMFINF
  implicit none
  include 'PRGPRM.f90'
  include 'DMCOM.f90'
  integer :: PTR(MAXSP,0:6,LST)
  integer :: INDEX(MAXTRE)
  call DMFINF_CHECKED(PTR,INDEX)
  return
end subroutine DMFINF
