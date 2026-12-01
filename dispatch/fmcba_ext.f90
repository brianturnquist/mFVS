!==========================!
!   dispatch : fmcba_ext   !
!==========================!
! DISPATCH $Id$
! External compatibility wrappers for FMCBA_MOD's FMCBA, SNGCOE, PNFGS, PNWET
! (SP11 + MOD14). They keep the legacy external symbol and argument types for
! callers outside the model and for callers not using the module. They are kept
! apart from the module so that no file uses a module it defines.
subroutine FMCBA(IYR,ISWTCH)
  use FMCBA_MOD, only: FMCBA_CHECKED => FMCBA
  implicit none
  integer :: IYR
  integer :: ISWTCH
  call FMCBA_CHECKED(IYR,ISWTCH)
  return
end subroutine FMCBA

subroutine SNGCOE()
  use FMCBA_MOD, only: SNGCOE_CHECKED => SNGCOE
  implicit none
  call SNGCOE_CHECKED()
  return
end subroutine SNGCOE

subroutine PNFGS(IFGS)
  use FMCBA_MOD, only: PNFGS_CHECKED => PNFGS
  implicit none
  integer :: IFGS
  call PNFGS_CHECKED(IFGS)
  return
end subroutine PNFGS

subroutine PNWET(IWET)
  use FMCBA_MOD, only: PNWET_CHECKED => PNWET
  implicit none
  integer :: IWET
  call PNWET_CHECKED(IWET)
  return
end subroutine PNWET
