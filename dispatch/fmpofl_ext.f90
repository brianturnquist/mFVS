!===========================!
!   dispatch : fmpofl_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrappers for FMPOFL_MOD's FMPOFL, FMPOFL_FMPTRH,
! FMPOFL_NPROB (SP11 + MOD14). They keep the legacy external symbol and
! argument types for callers outside the model and for callers not using the
! module. They are kept apart from the module so that no file uses a module it
! defines.
subroutine FMPOFL(IYR,FMD,LNMOUT)
  use FMPOFL_MOD, only: FMPOFL_CHECKED => FMPOFL
  implicit none
  integer :: IYR
  integer :: FMD
  logical :: LNMOUT
  call FMPOFL_CHECKED(IYR,FMD,LNMOUT)
  return
end subroutine FMPOFL

subroutine FMPOFL_FMPTRH(IYR,MXI,PRB,FLM1,FLM2,PTR1,PTR2)
  use FMPOFL_MOD, only: FMPOFL_FMPTRH_CHECKED => FMPOFL_FMPTRH
  implicit none
  integer :: IYR
  integer :: MXI
  real :: PRB(MXI)
  real :: FLM1
  real :: FLM2
  real :: PTR1
  real :: PTR2
  call FMPOFL_FMPTRH_CHECKED(IYR,MXI,PRB,FLM1,FLM2,PTR1,PTR2)
  return
end subroutine FMPOFL_FMPTRH

subroutine FMPOFL_NPROB(Z,P,Q,PDF)
  use FMPOFL_MOD, only: FMPOFL_NPROB_CHECKED => FMPOFL_NPROB
  implicit none
  double precision :: Z
  double precision :: P
  double precision :: Q
  double precision :: PDF
  call FMPOFL_NPROB_CHECKED(Z,P,Q,PDF)
  return
end subroutine FMPOFL_NPROB
