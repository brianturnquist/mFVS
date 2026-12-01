!================!
!   cr : gemht   !
!================!
! CR $Id$
! External compatibility wrapper for GEMHT_MOD's GEMHT (MOD12f). It keeps the
! legacy external symbol and argument types for any caller not using the
! module.
subroutine GEMHT(IMODTY,HHE,HHU,SI,DP,H,IS,BAT,AP,BAUTBA,CCF,DGI,BARK,IHTG,HTGI)
  use GEMHT_MOD, only: GEMHT_CHECKED => GEMHT
  implicit none
  integer :: IMODTY
  real :: HHE
  real :: HHU
  real :: SI
  real :: DP
  real :: H
  integer :: IS
  real :: BAT
  real :: AP
  real :: BAUTBA
  real :: CCF
  real :: DGI
  real :: BARK
  integer :: IHTG
  real :: HTGI
  call GEMHT_CHECKED(IMODTY,HHE,HHU,SI,DP,H,IS,BAT,AP,BAUTBA,CCF,DGI,BARK,IHTG,HTGI)
  return
end subroutine GEMHT
