!==============================!
!   Check debugging requests   !
!==============================!
! BASE $Id$
! External compatibility wrappers for DBCHK_MOD's DBCHK (MOD13a). It keeps the
! legacy external symbol and argument types for API clients and any caller not
! yet using the module.

subroutine DBCHK(LDEBG,SUBIN,NC,ICYC)
  use DBCHK_MOD, only: DBCHK_CHECKED => DBCHK
  implicit none
  logical :: LDEBG
  character(len=*) :: SUBIN
  integer :: NC
  integer :: ICYC
  call DBCHK_CHECKED(LDEBG,SUBIN,NC,ICYC)
  return
end subroutine DBCHK
