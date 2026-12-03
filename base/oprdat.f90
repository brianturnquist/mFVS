!======================================!
!   Read additional activity records   !
!======================================!
! BASE $Id$
! External compatibility wrappers for OPRDAT_MOD's OPRDAT (MOD13b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine OPRDAT(JEXOPT,KODE)
  use OPRDAT_MOD, only: OPRDAT_CHECKED => OPRDAT
  implicit none
  integer :: JEXOPT
  integer :: KODE
  call OPRDAT_CHECKED(JEXOPT,KODE)
  return
end subroutine OPRDAT
