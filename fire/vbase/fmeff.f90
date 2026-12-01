!========================!
!   fire/vbase : fmeff   !
!========================!
! FIRE-VBASE $Id$
! External compatibility wrapper for FMEFF_MOD's FMEFF (SP11 + MOD14). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine FMEFF(IYR,FM,FLAME,ICALL,POMORT,PVOLKL,MKODE,PSBURN)
  use FMEFF_MOD, only: FMEFF_CHECKED => FMEFF
  implicit none
  integer :: IYR
  integer :: FM
  real :: FLAME
  integer :: ICALL
  real :: POMORT
  real :: PVOLKL
  integer :: MKODE
  real :: PSBURN
  call FMEFF_CHECKED(IYR,FM,FLAME,ICALL,POMORT,PVOLKL,MKODE,PSBURN)
  return
end subroutine FMEFF
