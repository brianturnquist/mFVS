!=================!
!   kt : ktfctr   !
!=================!
! KT $Id$
! External compatibility wrapper for KTFCTR_MOD's KTFCTR (MOD12f). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine KTFCTR(ISPC,DTOP,D,RCF)
  use KTFCTR_MOD, only: KTFCTR_CHECKED => KTFCTR
  implicit none
  integer :: ISPC
  real :: DTOP
  real :: D
  real :: RCF
  call KTFCTR_CHECKED(ISPC,DTOP,D,RCF)
  return
end subroutine KTFCTR
