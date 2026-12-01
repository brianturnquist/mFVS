!===============================!
!   dispatch : dbsstandin_ext   !
!===============================!
! DISPATCH $Id$
! External compatibility wrapper for DBSSTANDIN_MOD's DBSSTANDIN (MOD12 +
! SP10). It keeps the legacy external symbol and argument types for callers
! outside the model and for callers not using the module. It is kept apart
! from the module so that no file uses a module it defines.
subroutine DBSSTANDIN(SQLSTR,LKECHO)
  use DBSSTANDIN_MOD, only: DBSSTANDIN_CHECKED => DBSSTANDIN
  implicit none
  character(len=*) :: SQLSTR
  logical :: LKECHO
  call DBSSTANDIN_CHECKED(SQLSTR,LKECHO)
  return
end subroutine DBSSTANDIN
