!=======================================!
!   Establish activity cycle pointers   !
!=======================================!
! BASE $Id$
! External compatibility wrappers for OPCYCL_MOD's OPCYCL (MOD13b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine OPCYCL(NCYC,IY)
  use OPCYCL_MOD, only: OPCYCL_CHECKED => OPCYCL
  implicit none
  include 'PRGPRM.f90'
  include 'OPCOM.f90'
  integer :: NCYC
  integer :: IY(MAXCY1)
  call OPCYCL_CHECKED(NCYC,IY)
  return
end subroutine OPCYCL
