!========================!
!   fire/base : fmfint   !
!========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMFINT_MOD's FMFINT (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMFINT(IYR,BYRAM,FLAME,FTYP,HPA,ICALL)
  use FMFINT_MOD, only: FMFINT_CHECKED => FMFINT
  implicit none
  integer :: IYR
  real :: BYRAM
  real :: FLAME
  integer :: FTYP
  real :: HPA
  integer :: ICALL
  call FMFINT_CHECKED(IYR,BYRAM,FLAME,FTYP,HPA,ICALL)
  return
end subroutine FMFINT
