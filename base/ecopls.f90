!=====================================!
!   Write economic activity records   !
!=====================================!
! BASE $Id$
! External compatibility wrappers for ECOPLS_MOD's ECOPLS (MOD13b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine ECOPLS(KEYWRD,IDISP,PARMS,J1,J2)
  use ECOPLS_MOD, only: ECOPLS_CHECKED => ECOPLS
  implicit none
  character(len=8) :: KEYWRD
  integer :: IDISP
  real :: PARMS(*)
  integer :: J1
  integer :: J2
  call ECOPLS_CHECKED(KEYWRD,IDISP,PARMS,J1,J2)
  return
end subroutine ECOPLS
