!=============================================!
!   Carry diameter growth prediction errors   !
!=============================================!
! BASE $Id$
! External compatibility wrappers for DGSCOR_MOD's DGSCOR (MOD13e). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine DGSCOR(SSIG,FRM,RHO,RHOCP,IT)
  use DGSCOR_MOD, only: DGSCOR_CHECKED => DGSCOR
  implicit none
  real :: SSIG
  real :: FRM
  real :: RHO
  real :: RHOCP
  integer :: IT
  call DGSCOR_CHECKED(SSIG,FRM,RHO,RHOCP,IT)
  return
end subroutine DGSCOR
