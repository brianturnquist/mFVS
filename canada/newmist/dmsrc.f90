!============================!
!   canada/newmist : dmsrc   !
!============================!
! CANADA-NEWMIST $Id$
! External compatibility wrapper for DMSRC_MOD's DMSRC (SP08 + MOD14). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine DMSRC(SP,D,PTR,INDEX,P,SRCI,SRCCD,SPTR)
  use DMSRC_MOD, only: DMSRC_CHECKED => DMSRC
  implicit none
  include 'PRGPRM.f90'
  include 'DMCOM.f90'
  integer :: SP
  real :: D(0:6)
  integer :: PTR(MAXSP,0:6,LST)
  integer :: INDEX(MAXTRE)
  real :: P(MAXTRE)
  integer :: SRCI(MAXTRE)
  real :: SRCCD(MAXTRE)
  integer :: SPTR(0:6)
  call DMSRC_CHECKED(SP,D,PTR,INDEX,P,SRCI,SRCCD,SPTR)
  return
end subroutine DMSRC
