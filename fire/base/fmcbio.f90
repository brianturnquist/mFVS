!========================!
!   fire/base : fmcbio   !
!========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMCBIO_MOD's FMCBIO (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMCBIO(D,KSP,ABIO,MBIO,RBIO)
  use FMCBIO_MOD, only: FMCBIO_CHECKED => FMCBIO
  implicit none
  real :: D
  integer :: KSP
  real :: ABIO
  real :: MBIO
  real :: RBIO
  call FMCBIO_CHECKED(D,KSP,ABIO,MBIO,RBIO)
  return
end subroutine FMCBIO
