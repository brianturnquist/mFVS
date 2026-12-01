!=============================!
!   canada/newmist : dmbshd   !
!=============================!
! CANADA-NEWMIST $Id$
! External compatibility wrapper for DMBSHD_MOD's DMBSHD (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine DMBSHD(ICS,IZ,IX,IVLEN,IVCNT)
  use DMBSHD_MOD, only: DMBSHD_CHECKED => DMBSHD
  implicit none
  include 'PRGPRM.f90'
  include 'DMCOM.f90'
  integer :: ICS(MXTRAJ,0:28,2)
  integer :: IZ
  integer :: IX
  integer :: IVLEN(MXTRAJ)
  integer :: IVCNT
  call DMBSHD_CHECKED(ICS,IZ,IX,IVLEN,IVCNT)
  return
end subroutine DMBSHD
