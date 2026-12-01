!=====================!
!   canada/bc : min   !
!=====================!
! CANADA-BC $Id$
! External compatibility wrapper for MIN_MOD's MIN (MOD12f). It keeps the
! legacy external symbol and argument types for any caller not using the
! module.
subroutine MIN(ISC,AGE,FIZ,DBH,HT,SH,TD,HTRUNC,GROSIMP,TVOLIMP)
  use MIN_MOD, only: MIN_CHECKED => MIN
  implicit none
  integer :: ISC
  integer :: AGE
  integer :: FIZ
  real :: DBH
  real :: HT
  real :: SH
  real :: TD
  real :: HTRUNC
  real :: GROSIMP
  real :: TVOLIMP
  call MIN_CHECKED(ISC,AGE,FIZ,DBH,HT,SH,TD,HTRUNC,GROSIMP,TVOLIMP)
  return
end subroutine MIN
