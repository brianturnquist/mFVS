!===================================!
!   Evaluate compiled expressions   !
!===================================!
! BASE $Id$
! External compatibility wrapper for ALGEVL_MOD's ALGEVL (MOD11a). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine ALGEVL(LREG,MXL,XREG,MXX,IOPCD,MXCD,IYR1,IYRCUR,LDB,JOUT,IRC)
  use ALGEVL_MOD, only: ALGEVL_CHECKED => ALGEVL
  implicit none
  logical :: LREG(MXL),LDB
  integer :: MXL,MXX,IOPCD(MXCD),MXCD,IYR1,IYRCUR,JOUT,IRC
  real    :: XREG(MXX)
  call ALGEVL_CHECKED(LREG,MXL,XREG,MXX,IOPCD,MXCD,IYR1,IYRCUR,LDB,JOUT,IRC)
  return
end subroutine ALGEVL
