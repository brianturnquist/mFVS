!==============================!
!   Write activity summaries   !
!==============================!
! BASE $Id$
! External compatibility wrappers for OPLIST_MOD's OPLIST and OPKEY (MOD13b).
! They keep the legacy external symbols and argument types for API clients and
! any caller not yet using the module.

subroutine OPLIST(LFIRST,NPLT,MGMID,ITITLE)
  use OPLIST_MOD, only: OPLIST_CHECKED => OPLIST
  implicit none
  logical :: LFIRST
  character(len=26) :: NPLT
  character(len=4) :: MGMID
  character(len=72) :: ITITLE
  call OPLIST_CHECKED(LFIRST,NPLT,MGMID,ITITLE)
  return
end subroutine OPLIST

subroutine OPKEY(IKEY)
  use OPLIST_MOD, only: OPKEY_CHECKED => OPKEY
  implicit none
  integer :: IKEY
  call OPKEY_CHECKED(IKEY)
  return
end subroutine OPKEY
