!===========================!
!   dispatch : ccfcal_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrapper for CCFCAL_MOD's CCFCAL (MOD12 + SP10). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine CCFCAL(ISPC,D,H,JCR,P,LTHIN,CCFT,CRWDTH,MODE)
  use CCFCAL_MOD, only: CCFCAL_CHECKED => CCFCAL
  implicit none
  integer :: ISPC
  real :: D
  real :: H
  integer :: JCR
  real :: P
  logical :: LTHIN
  real :: CCFT
  real :: CRWDTH
  integer :: MODE
  call CCFCAL_CHECKED(ISPC,D,H,JCR,P,LTHIN,CCFT,CRWDTH,MODE)
  return
end subroutine CCFCAL
