!====================================!
!   Compile user defined variables   !
!====================================!
! BASE $Id$
! External compatibility wrapper for EVUSRV_MOD's EVUSRV (MOD11b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine EVUSRV(RECORD,KEYWRD,ARRAY,LNOTBK,IREAD,JOSTND,LDEBUG,IRECNT)
  use EVUSRV_MOD, only: EVUSRV_CHECKED => EVUSRV
  implicit none
  character(len=*) :: RECORD
  character(len=8) :: KEYWRD
  real    :: ARRAY(12)
  logical :: LNOTBK(12),LDEBUG
  integer :: IREAD,JOSTND,IRECNT
  call EVUSRV_CHECKED(RECORD,KEYWRD,ARRAY,LNOTBK,IREAD,JOSTND,LDEBUG,IRECNT)
  return
end subroutine EVUSRV
