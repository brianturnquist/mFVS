!========================!
!   fire/base : fmscro   !
!========================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMSCRO_MOD's FMSCRO (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for any caller not using
! the module.
subroutine FMSCRO(I,SP,DEADYR,DSNAGS,ICALL)
  use FMSCRO_MOD, only: FMSCRO_CHECKED => FMSCRO
  implicit none
  integer :: I
  integer :: SP
  integer :: DEADYR
  real :: DSNAGS
  integer :: ICALL
  call FMSCRO_CHECKED(I,SP,DEADYR,DSNAGS,ICALL)
  return
end subroutine FMSCRO
