!==========================!
!   fire/vbase : fmcrowe   !
!==========================!
! FIRE-VBASE $Id$
! External compatibility wrapper for FMCROWE_MOD's FMCROWE (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMCROWE(SPILS,SPIYV,D,H,IC,SG,XV)
  use FMCROWE_MOD, only: FMCROWE_CHECKED => FMCROWE
  implicit none
  integer :: SPILS
  integer :: SPIYV
  real :: D
  real :: H
  integer :: IC
  real :: SG
  real :: XV(0:5)
  call FMCROWE_CHECKED(SPILS,SPIYV,D,H,IC,SG,XV)
  return
end subroutine FMCROWE
