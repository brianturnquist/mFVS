!============================!
!   Compress the tree list   !
!============================!
! BASE $Id$
! External compatibility wrappers for COMPRS_MOD's COMPRS (MOD13e). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine COMPRS(NCLAS,PN1)
  use COMPRS_MOD, only: COMPRS_CHECKED => COMPRS
  implicit none
  integer :: NCLAS
  real :: PN1
  call COMPRS_CHECKED(NCLAS,PN1)
  return
end subroutine COMPRS
