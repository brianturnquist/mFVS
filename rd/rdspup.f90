!=================!
!   rd : rdspup   !
!=================!
! RD $Id$
! External compatibility wrapper for RDSPUP_MOD's RDSPUP (SP08 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine RDSPUP(I,ISL,IISP,TP,DIAM,RTD)
  use RDSPUP_MOD, only: RDSPUP_CHECKED => RDSPUP
  implicit none
  integer :: I
  integer :: ISL
  integer :: IISP
  real :: TP
  real :: DIAM
  real :: RTD
  call RDSPUP_CHECKED(I,ISL,IISP,TP,DIAM,RTD)
  return
end subroutine RDSPUP
