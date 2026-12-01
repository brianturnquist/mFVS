!============================!
!   dispatch : fmsfall_ext   !
!============================!
! DISPATCH $Id$
! External compatibility wrappers for FMSFALL_MOD's FMSFALL (SP11 + MOD14). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine FMSFALL(IYR,KSP,D,ORIGDEN,DENTTL,ISWTCH,RSOFT,RSMAL,DFALLN)
  use FMSFALL_MOD, only: FMSFALL_CHECKED => FMSFALL
  implicit none
  integer :: IYR
  integer :: KSP
  real :: D
  real :: ORIGDEN
  real :: DENTTL
  integer :: ISWTCH
  real :: RSOFT
  real :: RSMAL
  real :: DFALLN
  call FMSFALL_CHECKED(IYR,KSP,D,ORIGDEN,DENTTL,ISWTCH,RSOFT,RSMAL,DFALLN)
  return
end subroutine FMSFALL
