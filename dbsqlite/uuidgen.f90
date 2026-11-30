!========================!
!   dbsqlite : uuidgen   !
!========================!
! DBSQLITE $Id$
! External compatibility wrapper for UUIDGEN_MOD's UUIDGEN (MOD11d). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine UUIDGEN(UUID)
  use UUIDGEN_MOD, only: UUIDGEN_CHECKED => UUIDGEN
  implicit none
  character(len=36) :: UUID
  call UUIDGEN_CHECKED(UUID)
  return
end subroutine UUIDGEN
