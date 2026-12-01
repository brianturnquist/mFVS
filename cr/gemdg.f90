!================!
!   cr : gemdg   !
!================!
! CR $Id$
! External compatibility wrapper for GEMDG_MOD's GEMDG (MOD12f). It keeps the
! legacy external symbol and argument types for any caller not using the
! module.
subroutine GEMDG(DDS,IMODTY,IS,BAUTBA,SPBA,SI,DP,BAT,BARK,CR,SLOPE,ASPECT,ELEV,PBAL,PCCFI,RELDEN,BAL)
  use GEMDG_MOD, only: GEMDG_CHECKED => GEMDG
  implicit none
  real :: DDS
  integer :: IMODTY
  integer :: IS
  real :: BAUTBA
  real :: SPBA
  real :: SI
  real :: DP
  real :: BAT
  real :: BARK
  real :: CR
  real :: SLOPE
  real :: ASPECT
  real :: ELEV
  real :: PBAL
  real :: PCCFI
  real :: RELDEN
  real :: BAL
  call GEMDG_CHECKED(DDS,IMODTY,IS,BAUTBA,SPBA,SI,DP,BAT,BARK,CR,SLOPE,ASPECT,ELEV,PBAL,PCCFI,RELDEN,BAL)
  return
end subroutine GEMDG
