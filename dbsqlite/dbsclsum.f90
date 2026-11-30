!=========================!
!   dbsqlite : dbsclsum   !
!=========================!
! DBSQLITE $Id$
! External compatibility wrapper for DBSCLSUM_MOD's DBSCLSUM (MOD11g). It
! keeps the legacy external symbol and argument types for API clients and any
! caller not yet using the module.
subroutine DBSCLSUM(CNPLT,IYR,SP,SPVIAB,SPBA,SPTPA,SPMORT1,SPMORT2, &
     & SPGMULT,SPSITGM,MXDENMLT,POTESTAB)
  use DBSCLSUM_MOD, only: DBSCLSUM_CHECKED => DBSCLSUM
  implicit none
  character(LEN = *) :: CNPLT,SP
  integer :: IYR
  real    :: SPVIAB,SPBA,SPTPA,SPMORT1,SPMORT2,SPGMULT,SPSITGM,MXDENMLT,&
       & POTESTAB
  call DBSCLSUM_CHECKED(CNPLT,IYR,SP,SPVIAB,SPBA,SPTPA,SPMORT1,SPMORT2,SPGMULT,SPSITGM,MXDENMLT,POTESTAB)
  return
end subroutine DBSCLSUM
