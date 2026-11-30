!==========================!
!   Read keyword records   !
!==========================!
! BASE $Id$
! External compatibility wrappers for KEYRDR_MOD's KEYRDR and KEYFN (MOD11c).
! They keep the legacy external symbols and argument types for API clients and
! any caller not yet using the module.
subroutine KEYRDR(INUNIT,IOUT,LDEBUG,KEYWRD,LNOTBK,ARRAY,IRECNT,KODE, &
     & KARD,LFLAG,LKECHO)
  use KEYRDR_MOD, only: KEYRDR_CHECKED => KEYRDR
  implicit none
  integer :: INUNIT,IOUT,IRECNT,KODE
  logical :: LDEBUG,LNOTBK(12),LFLAG,LKECHO
  character(len=8) :: KEYWRD
  real    :: ARRAY(12)
  character(len=10) :: KARD(12)
  call KEYRDR_CHECKED(INUNIT,IOUT,LDEBUG,KEYWRD,LNOTBK,ARRAY,IRECNT,KODE,KARD,LFLAG,LKECHO)
  return
end subroutine KEYRDR

subroutine KEYFN(CFN)
  use KEYRDR_MOD, only: KEYFN_CHECKED => KEYFN
  implicit none
  character(len=*) :: CFN
  call KEYFN_CHECKED(CFN)
  return
end subroutine KEYFN
