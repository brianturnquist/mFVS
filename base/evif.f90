!===============================================!
!   Compile and store conditional expressions   !
!===============================================!
! BASE $Id$
! External compatibility wrapper for EVIF_MOD's EVIF (MOD11b). It keeps the
! legacy external symbol and argument types for API clients and any caller not
! yet using the module.
subroutine EVIF(KEYWRD,ARRAY,LNOTBK,IRECNT,IREAD,RECORD,KARD,JOSTND, &
     & LDEBUG,LKECHO)
  use EVIF_MOD, only: EVIF_CHECKED => EVIF
  implicit none
  character(len=8) :: KEYWRD
  real    :: ARRAY(12)
  logical :: LNOTBK(12),LDEBUG,LKECHO
  integer :: IRECNT,IREAD,JOSTND
  character(len=*) :: RECORD
  character(len=10) :: KARD(12)
  call EVIF_CHECKED(KEYWRD,ARRAY,LNOTBK,IRECNT,IREAD,RECORD,KARD,JOSTND,LDEBUG,LKECHO)
  return
end subroutine EVIF
