!============================!
!   Store activity strings   !
!============================!
! BASE $Id$
! External compatibility wrappers for OPCACT_MOD's OPCACT (MOD13b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine OPCACT(KODE,CSTR)
  use OPCACT_MOD, only: OPCACT_CHECKED => OPCACT
  implicit none
  integer :: KODE
  character(len=*) :: CSTR
  call OPCACT_CHECKED(KODE,CSTR)
  return
end subroutine OPCACT
