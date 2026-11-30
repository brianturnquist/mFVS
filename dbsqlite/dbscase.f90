!========================!
!   dbsqlite : dbscase   !
!========================!
! DBSQLITE $Id$
! External compatibility wrappers for DBSCASE_MOD's DBSCASE, DBSVKFN, DBSWW2
! and REMOVEQUOTES (MOD11d). They keep the legacy external symbols and
! argument types for API clients and any caller not yet using the module.
subroutine DBSCASE(IFORSURE)
  use DBSCASE_MOD, only: DBSCASE_CHECKED => DBSCASE
  implicit none
  integer :: IFORSURE
  call DBSCASE_CHECKED(IFORSURE)
  return
end subroutine DBSCASE

subroutine DBSVKFN(CFN)
  use DBSCASE_MOD, only: DBSVKFN_CHECKED => DBSVKFN
  implicit none
  character(len=*) :: CFN
  call DBSVKFN_CHECKED(CFN)
  return
end subroutine DBSVKFN

subroutine DBSWW2(CID)
  use DBSCASE_MOD, only: DBSWW2_CHECKED => DBSWW2
  implicit none
  character(len=36) :: CID
  call DBSWW2_CHECKED(CID)
  return
end subroutine DBSWW2

subroutine REMOVEQUOTES(CS)
  use DBSCASE_MOD, only: REMOVEQUOTES_CHECKED => REMOVEQUOTES
  implicit none
  character(LEN = *) :: CS
  call REMOVEQUOTES_CHECKED(CS)
  return
end subroutine REMOVEQUOTES
