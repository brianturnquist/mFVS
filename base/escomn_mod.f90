!=======================!
!   base : escomn_mod
!=======================!
! Establishment model controls and species tables.
module ESCOMN_MOD
  implicit none
  private

  include 'PRGPRM.f90'

  public :: IHAB, IPHY, IPREP, NNID, IFT0, IFORCD, IFORST, ISPSPE, BAA, BAALN, BAASQ, BWAF, &
       &BWB4, ELEVSQ, REGT, SLO, SQBWAF, SQREGT, TIME, XCOS, XCOSAS, XSIN, XSINAS, BNORML, &
       &DBHMID, HHTMAX, OCURHT, OCURNF, SUMPI, SUMPX, XMIN, OCURFT

  !     COMMON AREA TO USE WITH ALL REGENERATION MODEL VARIANTS.
  !     BE SURE TO INCLUDE PRGPRM BEFORE ESCOMN.
  !     USED IN ESADVH, ESBLKD, ESDLAY, ESGENT, ESNSPE, ESPADV, ESPREP, ESPSUB,
  !     ESPXCS, ESSUBH, ESTAB, ESTIME, ESTOCK, ESTPP, ESTUMP, & ESUCKR.

  ! Variables
  integer :: IHAB,IPHY,IPREP,NNID,IFT0

  !  TABLE STORAGE IS SHARED; VARCFG_MOD HOLDS THE ACTIVE LENGTHS (SP14A).
  integer :: IFORCD(MXFRCDS),IFORST(MXFRCDS),ISPSPE(NSPSPE)

  real    :: BAA,BAALN,BAASQ,BWAF,BWB4,ELEVSQ,REGT,SLO,SQBWAF,SQREGT
  real    :: TIME,XCOS,XCOSAS,XSIN,XSINAS

  real    :: BNORML(20),DBHMID(NDBHCL),HHTMAX(MAXSP),OCURHT(16,MAXSP)
  real    :: OCURNF(MXFRCDS,MAXSP),SUMPI(MAXSP),SUMPX(MAXSP)
  real    :: XMIN(MAXSP),OCURFT(MAXSP,14)

  !  VARIABLE DEFINITIONS:

  !     BAA --
  !   BAALN --
  !   BAASQ --
  !  BNORML --
  !    BWAF --
  !    BWB4 --
  !  DBHMID --
  !  ELEVSQ --
  !  HHTMAX --
  !  IFORCD --
  !  IFORST --
  !    IHAB --
  !    IPHY --
  !   IPREP --
  !  ISPSPE --
  !    NNID --
  !  OCURHT --
  !  OCURNF --
  !    REGT --
  !     SLO --
  !  SQBWAF --
  !  SQREGT --
  !   SUMPI --
  !   SUMPX --
  !    TIME --
  !    XCOS --
  !  XCOSAS --
  !    XMIN --
  !    XSIN --
  !  XSINAS --
  !  OCURFT -- (AK)
  !    IFT0 -- (AK)
end module ESCOMN_MOD
