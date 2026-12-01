!========================!
!   fire/base : fmcfir   !
!========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMCFIR_MOD's FMCFIR (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMCFIR(IYR,FMOIS,WMULT,SWIND,CFTMP,OINIT1,OACT1,HPA)
  use FMCFIR_MOD, only: FMCFIR_CHECKED => FMCFIR
  implicit none
  integer :: IYR
  integer :: FMOIS
  real :: WMULT
  integer :: SWIND
  character(len=8) :: CFTMP
  real :: OINIT1(3)
  real :: OACT1(3)
  real :: HPA
  call FMCFIR_CHECKED(IYR,FMOIS,WMULT,SWIND,CFTMP,OINIT1,OACT1,HPA)
  return
end subroutine FMCFIR
