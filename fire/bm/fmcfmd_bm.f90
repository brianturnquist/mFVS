!======================!
!   fire/bm : fmcfmd   !
!======================!
! FIRE-BM $Id$
! External compatibility wrappers for FMCFMD_BM_MOD's BMSTAGE and BMSZCLS (SP11
! + MOD14). They keep the legacy external symbol and argument types for any
! caller not using the module.
subroutine BMSTAGE(CCA,CCB,LA)
  use FMCFMD_BM_MOD, only: BMSTAGE_CHECKED => BMSTAGE
  implicit none
  include 'PRGPRM.f90'
  real :: CCA
  real :: CCB
  logical :: LA(MAXTRE)
  call BMSTAGE_CHECKED(CCA,CCB,LA)
  return
end subroutine BMSTAGE

subroutine BMSZCLS(D,P,VL,N,WDOM)
  use FMCFMD_BM_MOD, only: BMSZCLS_CHECKED => BMSZCLS
  implicit none
  real :: D(N)
  real :: P(N)
  logical :: VL(N)
  integer :: N
  real :: WDOM(13)
  call BMSZCLS_CHECKED(D,P,VL,N,WDOM)
  return
end subroutine BMSZCLS
