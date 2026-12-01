!=============================!
!   canada/newmist : dmadlv   !
!=============================!
! CANADA-NEWMIST $Id$
! External compatibility wrapper for DMADLV_MOD's DMADLV (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine DMADLV(SRCIND,CNT,SFLD,IFLD,MSHHT,DIST,LEVEL,SHD,SHD0,II,EB)
  use DMADLV_MOD, only: DMADLV_CHECKED => DMADLV
  implicit none
  include 'PRGPRM.f90'
  include 'DMCOM.f90'
  integer :: SRCIND
  integer :: CNT
  real :: SFLD(MXHT)
  real :: IFLD(MXHT)
  integer :: MSHHT
  integer :: DIST
  real :: LEVEL
  real :: SHD(MXHT)
  real :: SHD0(MXHT)
  integer :: II
  integer :: EB
  call DMADLV_CHECKED(SRCIND,CNT,SFLD,IFLD,MSHHT,DIST,LEVEL,SHD,SHD0,II,EB)
  return
end subroutine DMADLV
