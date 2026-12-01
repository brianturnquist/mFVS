!================!
!   cr : gemcr   !
!================!
! CR $Id$
! External compatibility wrapper for GEMCR_MOD's GEMCR (MOD12f). It keeps the
! legacy external symbol and argument types for any caller not using the
! module.
subroutine GEMCR(IMODTY,IS,CR,BAU,BAT,HF,DF,H,RELDEN,PCTI)
  use GEMCR_MOD, only: GEMCR_CHECKED => GEMCR
  implicit none
  integer :: IMODTY
  integer :: IS
  real :: CR
  real :: BAU
  real :: BAT
  real :: HF
  real :: DF
  real :: H
  real :: RELDEN
  real :: PCTI
  call GEMCR_CHECKED(IMODTY,IS,CR,BAU,BAT,HF,DF,H,RELDEN,PCTI)
  return
end subroutine GEMCR
