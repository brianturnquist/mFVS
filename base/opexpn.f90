!===============================!
!   Expand activity schedules   !
!===============================!
! BASE $Id$
! External compatibility wrappers for OPEXPN_MOD's OPEXPN (MOD13b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine OPEXPN(IOUT,NCYC,IY)
  use OPEXPN_MOD, only: OPEXPN_CHECKED => OPEXPN
  implicit none
  include 'PRGPRM.f90'
  include 'OPCOM.f90'
  integer :: IOUT
  integer :: NCYC
  integer :: IY(MAXCY1)
  call OPEXPN_CHECKED(IOUT,NCYC,IY)
  return
end subroutine OPEXPN
