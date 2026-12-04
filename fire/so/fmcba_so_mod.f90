!=====================!
!   fire/so : fmcba   !
!=====================!
! FIRE-SO $Id$
! SO implementation of FMCBA, SNGCOE (SP11 + MOD14), renamed FMCBA_SO,
! SNGCOE_SO. The SO BINDIMPL routine binds them to the dispatcher in
! dispatch/fmcba_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module FMCBA_SO_MOD
  implicit none
  private
  public :: FMCBA_SO, SNGCOE_SO

contains

  subroutine FMCBA_SO (IYR,ISWTCH)
    use COVOLP_MOD, only: COVOLP
    use VARCFG_MOD, only: CFG_MAXSP
    use FMPHOTOVAL_MOD, only: FMPHOTOVAL
    use DBCHK_MOD, only: DBCHK
    use RCDSET_MOD, only: RCDSET
    use OPFIND_MOD, only: OPFIND, OPGET, OPDONE
    use SSTAGE_MOD, only: FMSSTAGE
    use FMCOM_MOD, only: ALLDWN, COVTYP, CURKIL, CWD, DECAYX, DKR, DKRCLS, FALLX, FMICR, FLIVE, &
         &FMPROB, HTX, LEAFLF, LFMON, PBSOFT, PBSMAL, PERCOV, PRDUFF, TFALL, TODUFF
    use FMFCOM_MOD, only: LSW, ICHABT
    use SSTGMC_MOD, only: CCMIN, GAPPCT, PCTSMX, SAWDBH, SSDBH, TPAMIN
    use ARRAYS_MOD, only: CRWDTH, DBH, ISP
    use PLOT_MOD, only: ITYPE, KODFOR
    use CONTRL_MOD, only: ICYC, ITRN, JOSTND, IY, CCCOEF
    implicit none

    !     SINGLE-STAND VERSION
    !     CALLED FROM: FMMAIN

    !  PURPOSE:
    !     FIND THE DOMINANT SPECIES (BY BASAL AREA). SET THE INITIAL LIVE
    !     AND DEAD FUEL VALUES AS WELL. THE DEAD FUELS ARE ONLY INITIALIZED
    !     IN THE FIRST YEAR, BUT COVTYP AND THE LIVE FUELS MUST BE DONE
    !     EACH YEAR.

    !  LOCAL VARIABLE DEFINITIONS:
    !     BAMOST:  THE HIGHEST BASAL AREA IN A SINGLE SPECIES
    !     COVINI:  THE SERAL COVER TYPE TO BE USED FOR INITIATING FUELS IN
    !              BARE STANDS. THE DIMENSION (92) MATCHES THE DIMENSION OF THE
    !              PLANT ASSOCIATION TABLE IN **HABTYP**
    !     TOTBA:   THE TOTAL BASAL AREA IN THE STAND (USED IN THE FUELS CALCS)
    !     OLDCOV:  THE COVER TYPE FROM THE PREVIOUS YEAR (USED IN YEARS WITH NO BA)
    !     ILOGMOD: THE 'PREVIOUS LOGGING' MODEL
    !     ISSX:    THE OTTMAN STRUCTURAL STAGE INDEX
    !     ISWTCH:  =1 if called by SVSTART
    !              =0 if called by any other subroutine (FMMAIN, FMPPHV)
    !     ISPX:    THE INDEX OF THE DOMINANT BASAL AREA SPECIES; AND THE INDEX
    !              TO THE COVER TYPE * STRUCTURAL STAGE DATA STRUCTURE COVRINI
    !  FUELINI CONTAINS INITIAL FUELS DATA FOR SHRUBS, HERBS, AND THE
    !  EIGHT FUEL TYPES (SEE *TYPE FUEL_STR* ABOVE FOR DETAILS), INDEXED
    !  BY THE FCC VEGETATION INDEX. THE 43 OBJECTS OF FUELINI REPRESENT ALL
    !  THE FCC INDICES PRESENT IN OTTMAR'S CROSSWALK DOCUMENT FOR FORESTED
    !  COVER TYPES IN THIS VARIANT.
    !  FUELINI(I,43)
    !     I=1   FCC VEGETATION NUMBER
    !     I=2   HERB
    !     I=3   SHRUB
    !     I=4   <0.25 "        1 HOUR FUELS, TONS/AC
    !     I=5   0.25 - 1"     10 HOUR FUELS, TONS/AC
    !     I=6   1 - 3"       100 HOUR FUELS, TONS/AC
    !     I=7   3 - 9"     1,000 HOUR FUELS, TONS/AC
    !     I=8   9 - 20"    10,000 HOUR FUELS, TONS/AC
    !     I=9   20 - 35"
    !     I=10  35 - 50"
    !     I=11  > 50"
    !     I=12  LITTER   ALWAYS ZERO: ABSENT FROM OTTMAR
    !     I=13  DUFF                         TONS/AC
    !     THE COVER TYPE (1-11) * 10 + STRUCTURAL STAGE (1-7) DEFINE, IN COMBINATION,
    !     THE SUITE OF APPLICABLE FCC'S. NOT ALL COMBINATIONS ARE PRESENT, SO THERE
    !     MAY BE INPUTS THAT WILL GIVE NO MATCH (ESPECIALLY IF SPECIES 11 IS DOMINANT).
    !  COVRINI(I,64)
    !     I=1  DOMINANT (SENSU BASAL AREA) SPECIES * 10 + SS C
    !     I=2-6 VECTOR OF PAST LOGGING MODELS
    !     I=2  NO APPARENT LOGGING
    !     I=3  REGENERATED
    !     I=4  SELECTIVELY HARVESTED
    !     I=5  THINNED
    !     I=6  PATCH CLEARCUT
    ! Common blocks
    include 'PRGPRM.f90'
    include 'FMPARM.f90'

    ! VARIABLE DECLARATIONS.

    ! Variables
    logical :: DEBUG
    integer :: COVRINI(6,218)
    integer :: MYACT(3),IDUM(1)
    integer :: ILOGMOD,ISSX,ISPX,IFMST
    integer :: COVINI(92)
    integer :: OLDCOV
    real    :: FUELINI(13,43)
    real    :: TBA(MAXSP)
    real    :: BAMOST
    real    :: STFUEL(MXFLCL,2),CW(MAXTRE)
    real    :: PRMS(12)

    integer :: IYR,KSP,I,ISZ,J,NPRM,IACTK,ISWTCH,JYR,IDC,IMODX,IPOSN,K
    real    :: TOTBA,PRCL,ADD,BA1,X3,FOTOVALS(9)
    real    :: DKRT(MXFLCL,4),PRDUFFT(MXFLCL,4),FOTOVAL(MXFLCL)
    integer :: SOHMC(92),SOWMD(92),TEMP,MOIST
    real    :: DKRADJ(3,3,3)

    !     EACH SO HABITAT CODE (in R6) MAPS TO EITHER HOT (1), MODERATE (2)
    !     OR COLD (3).  (FROM FMR6SDCY)

    data (SOHMC(I), I = 1,  50) /&
         &2, 2, 2, 3, 3, 3, 3, 3, 3, 3,&
         &2, 2, 2, 2, 2, 2, 2, 2, 2, 2,&
         &2, 2, 2, 2, 2, 2, 2, 2, 2, 3,&
         &3, 1, 2, 2, 2, 2, 2, 2, 2, 3,&
         &3, 3, 1, 3, 1, 2, 2, 2, 1, 1/
    data (SOHMC(I), I = 51,  92) /&
         &1, 1, 1, 1, 2, 2, 1, 2, 2, 2,&
         &2, 2, 2, 2, 2, 2, 2, 2, 2, 2,&
         &2, 2, 2, 2, 1, 3, 2, 2, 2, 1,&
         &2, 2, 2, 2, 2, 2, 2, 2, 2, 2,&
         &2, 2/

    !     EACH SO HABITAT CODE MAPS TO EITHER WET (1), MESIC (2) OR DRY (3).  (FROM FMR6SDCY)

    data (SOWMD(I), I = 1,  50) /&
         &2, 2, 2, 1, 1, 2, 1, 1, 3, 3,&
         &3, 3, 3, 3, 3, 3, 3, 3, 3, 2,&
         &1, 2, 1, 1, 2, 1, 1, 2, 1, 3,&
         &1, 3, 3, 3, 3, 3, 3, 3, 3, 3,&
         &3, 3, 3, 3, 3, 3, 3, 2, 3, 3/
    data (SOWMD(I), I = 51,  92) /&
         &3, 3, 3, 3, 3, 3, 3, 3, 3, 3,&
         &3, 3, 2, 3, 3, 3, 2, 3, 2, 2,&
         &2, 2, 3, 2, 3, 1, 2, 2, 2, 3,&
         &1, 3, 3, 3, 3, 2, 3, 2, 2, 2,&
         &1, 2/

    data (((DKRADJ(I,J,K), K = 1,3), J = 1,3), I = 1,3) /&
         &1.7,    2,  1.7, 1.49, 1.91, 1.49,  0.75, 0.85,  0.75,&
         &1.35, 1.85, 1.35,    1,  1.7,    1, 0.875,  1.2, 0.875,&
         &1.21, 1.79, 1.21, 1.14, 1.76, 1.14,  0.75, 0.85,  0.75/

    data IDUM / 0 / ! FOR CALL TO COVOLP

    data ((FUELINI(I,J),I = 1,13),J = 1,10) /&
         &1,0.3,0.4,0.5,0.8,1.7, 1.9,3.0,0.0,0.0,0.0,0.0, 2.3,&
         &4,0.5,0.5,0.1,1.5,2.2, 1.1,1.8,3.3,0.0,0.0,0.0, 6.0,&
         &7,0.8,0.4,0.1,0.6,1.6, 0.4,1.0,5.6,0.0,0.0,0.0, 9.8,&
         &8,0.0,0.0,0.1,1.6,4.2, 2.1,2.9,4.7,0.0,0.0,0.0, 9.8,&
         &10,0.5,2.5,0.2,1.2,2.3, 2.3,2.4,2.0,0.0,0.0,0.0,12.8,&
         &11,0.5,0.5,0.0,1.5,4.9,10.1,6.2,4.0,0.0,0.0,0.0,12.8,&
         &15,0.0,0.0,0.5,3.4,2.3, 1.9,0.0,0.0,0.0,0.0,0.0, 8.3,&
         &20,0.0,0.0,0.5,5.2,7.0, 3.9,0.0,0.0,0.0,0.0,0.0, 8.3,&
         &25,0.0,0.0,0.5,5.5,6.7,12.8,0.0,3.5,0.0,0.0,0.0, 8.3,&
         &32,0.0,0.0,0.5,2.3,4.8, 4.3,6.2,0.0,0.0,0.0,0.0, 6.0/
    data ((FUELINI(I,J),I = 1,13),J = 11,20) /&
         &36,0.0,0.0,0.5,3.8,7.4, 7.1, 4.6,6.6,0.0,0.0,0.0, 6.0,&
         &40,0.0,0.0,0.5,2.7,5.0, 5.7, 2.0,2.0,0.0,0.0,0.0, 6.0,&
         &44,0.0,0.0,0.5,2.4,5.1,10.2, 8.6,3.0,0.0,0.0,0.0, 6.0,&
         &48,0.0,0.0,0.5,2.4,5.1,14.0,11.0,5.0,0.0,0.0,0.0, 6.0,&
         &52,0.5,0.5,0.6,2.3,1.9, 2.0, 0.0,0.0,0.0,0.0,0.0, 2.3,&
         &53,0.5,0.5,0.5,1.3,3.0, 4.5, 1.5,0.0,0.0,0.0,0.0, 2.3,&
         &56,0.5,0.5,0.5,1.3,3.0, 4.5, 1.5,0.0,0.0,0.0,0.0, 9.1,&
         &57,0.3,0.4,0.4,0.6,1.1, 8.8, 7.2,0.0,0.0,0.0,0.0, 9.1,&
         &58,0.3,0.4,0.7,1.1,1.5, 3.1, 4.7,0.0,0.0,0.0,0.0,15.9,&
         &59,0.7,0.7,0.5,1.8,3.5,12.3, 2.3,0.0,0.0,0.0,0.0,15.9/
    data ((FUELINI(I,J),I = 1,13),J = 21,30) /&
         &61,0.3,0.4,0.5,1.2, 1.2, 2.5, 5.2, 2.0,0.0,0.0,0.0,20.4,&
         &62,0.8,0.5,0.5,2.6, 4.3, 7.0,10.5, 3.0,0.0,0.0,0.0,20.4,&
         &66,0.0,0.0,0.5,2.7, 5.5, 2.3, 0.0, 0.0,0.0,0.0,0.0, 8.3,&
         &71,0.0,0.0,0.5,5.2,13.0, 3.9, 0.0, 0.0,0.0,0.0,0.0, 8.3,&
         &76,0.0,0.0,0.5,5.5,13.7, 8.8, 0.0, 3.5,0.0,0.0,0.0, 8.3,&
         &83,0.0,0.0,0.5,3.2, 4.8,12.3, 5.4, 1.0,0.0,0.0,0.0,15.1,&
         &87,0.0,0.0,0.5,2.1, 6.3,10.3,10.8,11.6,0.0,0.0,0.0,15.1,&
         &95,0.0,0.0,0.5,3.9, 4.8,10.0, 5.5, 6.9,0.0,0.0,0.0,15.1,&
         &99,0.0,0.0,0.5,2.1, 6.3,10.3,10.8,11.6,0.0,0.0,0.0,15.1,&
         &103,0.3,0.4,0.5,0.8, 1.7, 0.9, 0.0, 0.0,0.0,0.0,0.0, 2.3/
    data ((FUELINI(I,J),I = 1,13),J = 31,40) /&
         &106,0.5,0.5,0.3,0.7,4.0, 0.8,0.0,0.0,0.0,0.0,0.0,3.8,&
         &107,0.5,0.5,0.4,1.2,7.4, 2.1,0.0,0.0,0.0,0.0,0.0,3.8,&
         &110,0.5,0.5,0.7,2.3,5.9, 5.1,2.0,0.0,0.0,0.0,0.0,4.5,&
         &112,0.3,0.4,0.2,0.9,1.7, 1.3,3.0,0.0,0.0,0.0,0.0,6.0,&
         &113,0.5,0.5,0.2,1.1,3.4,14.8,3.5,0.0,0.0,0.0,0.0,6.0,&
         &117,0.0,0.0,0.5,2.4,2.3, 1.9,0.0,0.0,0.0,0.0,0.0,9.8,&
         &122,0.0,0.0,0.5,2.1,7.0, 5.3,0.0,0.0,0.0,0.0,0.0,9.8,&
         &127,0.0,0.0,0.5,5.5,6.7,12.8,0.0,3.5,0.0,0.0,0.0,9.8,&
         &134,0.0,0.0,0.5,1.7,4.1, 6.5,5.2,0.0,0.0,0.0,0.0,5.3,&
         &138,0.0,0.0,0.5,2.5,6.6,15.8,1.2,0.0,0.0,0.0,0.0,5.3/
    data ((FUELINI(I,J),I = 1,13),J = 41,43) /&
         &146,0.0,0.0,0.5,1.7,4.1, 6.5,5.2,0.0,0.0,0.0,0.0,5.3,&
         &150,0.0,0.0,0.5,2.5,6.6,15.8,1.2,0.0,0.0,0.0,0.0,5.3,&
         &160,0.7,3.3,0.2,0.4,0.8, 0.0,0.0,0.0,0.0,0.0,0.0,2.3/

    !  COVRINI CONTAINS THE APPROPRIATE FCC MODEL (FROM OTTMAN), GIVEN THE
    !  LEADING COVER TYPE (COVINDX) AND STRUCTURAL STAGE (STRINDX).
    !  COVER TYPE AND STRUCTURAL STAGE ARE COMBINED IN THE FIRST ELEMENT OF
    !  THE STRUCTURE BY MULTIPLYING COVER TYPE * 10, THEN ADDING THE STRUCTURAL
    !  TYPE. SO 53 IS COVER TYPE 5 (MOUNTAIN HEMLOCK) WITH STRUCTURAL STAGE 3
    !  (STEM EXCLUSION CLOSED CANOPY). THE STRUCTURAL STAGES DO NOT ALL
    !  CORRESPOND TO THE FVS DEFINITIONS. IN PARTICULAR, THERE IS NO BAREGROUND
    !  STAGE, AND THE STEM EXCLUSION STAGE IS DIVIDED INTO 2 FORMS, OPEN AND
    !  CLOSED CANOPY. THESE DIFFERENCES ARE HANDLED IN THE CODE. LASTLY, THE
    !  COVRINI VECTOR MAPS THE LOGGING HISTORY. THERE ARE 5 KINDS OF
    !  LOGGING HISTORY. GENERALLY ONLY THE FIRST IS USED. THE REST ARE INCLUDED
    !  BECAUSE THEY MAY BE UNDER USER CONTROL IN THE FUTURE. THEY ARE:
    !    I=2    NO LOGGING APPARENT
    !    I=3    REGENERATED
    !    I=4    SELECTIVELY HARVESTED
    !    I=5    THINNED
    !    I=6    PATCH CLEARCUT

    data ((COVRINI(I,J),I = 1,6),J = 1,20) /&
         &11,  52,  52,  52,  66,  52,&
         &12,  53,  53,  71,  71,  76,&
         &13,  56,  56,  71,  71,  76,&
         &14,  58,  58,  83,  83,  87,&
         &15,  58,  58,  83,  83,  87,&
         &16,  57,  57,  95,  95,  99,&
         &17,  61,  61,  95,  95,  99,&
         &31,  52,  52,  52,  66,  52,&
         &32,  53,  53,  71,  71,  76,&
         &33,  56,  56,  71,  71,  76,&
         &34,  58,  58,  83,  83,  87,&
         &35,  58,  58,  83,  83,  87,&
         &36,  62,  62,  95,  95,  99,&
         &37,  62,  62,  95,  95,  99,&
         &41,  52,  52,  52,  66,  52,&
         &42,  53,  53,  71,  71,  76,&
         &43,  56,  56,  71,  71,  76,&
         &44,  58,  58,  83,  83,  87,&
         &45,  58,  58,  83,  83,  87,&
         &46,  62,  62,  95,  95,  99/
    data ((COVRINI(I,J),I = 1,6),J = 21,40) /&
         &47,  62,  62,  95,  95,  99,&
         &51,  52,  52,  52,  66,  52,&
         &52,  53,  53,  71,  71,  76,&
         &53,  56,  56,  71,  71,  76,&
         &54,  58,  58,  83,  83,  87,&
         &55,  58,  58,  83,  83,  87,&
         &56,  62,  62,  95,  95,  99,&
         &57,  62,  62,  95,  95,  99,&
         &61,  52,  52,  52,  66,  52,&
         &62,  53,  53,  71,  71,  76,&
         &63,  56,  56,  71,  71,  76,&
         &64,  58,  58,  83,  83,  87,&
         &65,  58,  58,  83,  83,  87,&
         &66,  62,  62,  95,  95,  99,&
         &67,  62,  62,  95,  95,  99,&
         &71, 103, 103, 103, 117, 127,&
         &72, 106, 106, 122, 122, 127,&
         &73, 107, 107, 122, 122, 127,&
         &74, 110, 110, 134, 134, 138,&
         &75, 110, 110, 134, 134, 138/
    data ((COVRINI(I,J),I = 1,6),J = 41,64) /&
         &76, 112, 112, 146, 146, 150,&
         &77, 113, 113, 146, 146, 150,&
         &81,  52,  52,  52,  66,  52,&
         &82,  53,  53,  71,  71,  76,&
         &83,  56,  56,  71,  71,  76,&
         &84,  59,  59,  83,  83,  87,&
         &85,  59,  59,  83,  83,  87,&
         &86,  61,  61,  87,  87,  87,&
         &87,  62,  62,  87,  87,  87,&
         &91,  52,  52,  52,  66,  52,&
         &92,  53,  53,  71,  71,  76,&
         &93,  56,  56,  71,  71,  76,&
         &94,  58,  58,  83,  83,  87,&
         &95,  58,  58,  83,  83,  87,&
         &96,  62,  62,  95,  95,  99,&
         &97,  62,  62,  95,  95,  99,&
         &101,   1,   4,   4,  15,   4,&
         &102,   4,   4,  15,  20,  25,&
         &103,   4,   4,  15,  20,  25,&
         &104,   8,   7,  32,  32,  36,&
         &105,   8,   7,  32,  32,  36,&
         &106,  10,  10,  40,  40,  48,&
         &107,  11,  11,  44,  44,  48,&
         &115, 160, 160, 106, 106, 107/
    !      for new species, copied doug-fir
    data ((COVRINI(I,J),I = 1,6),J = 65,113) /&
         &121,  52,  52,  52,  66,  52,&
         &122,  53,  53,  71,  71,  76,&
         &123,  56,  56,  71,  71,  76,&
         &124,  58,  58,  83,  83,  87,&
         &125,  58,  58,  83,  83,  87,&
         &126,  62,  62,  95,  95,  99,&
         &127,  62,  62,  95,  95,  99,&
         &131,  52,  52,  52,  66,  52,&
         &132,  53,  53,  71,  71,  76,&
         &133,  56,  56,  71,  71,  76,&
         &134,  58,  58,  83,  83,  87,&
         &135,  58,  58,  83,  83,  87,&
         &136,  62,  62,  95,  95,  99,&
         &137,  62,  62,  95,  95,  99,&
         &141,  52,  52,  52,  66,  52,&
         &142,  53,  53,  71,  71,  76,&
         &143,  56,  56,  71,  71,  76,&
         &144,  58,  58,  83,  83,  87,&
         &145,  58,  58,  83,  83,  87,&
         &146,  62,  62,  95,  95,  99,&
         &147,  62,  62,  95,  95,  99,&
         &151,  52,  52,  52,  66,  52,&
         &152,  53,  53,  71,  71,  76,&
         &153,  56,  56,  71,  71,  76,&
         &154,  58,  58,  83,  83,  87,&
         &155,  58,  58,  83,  83,  87,&
         &156,  62,  62,  95,  95,  99,&
         &157,  62,  62,  95,  95,  99,&
         &161,  52,  52,  52,  66,  52,&
         &162,  53,  53,  71,  71,  76,&
         &163,  56,  56,  71,  71,  76,&
         &164,  58,  58,  83,  83,  87,&
         &165,  58,  58,  83,  83,  87,&
         &166,  62,  62,  95,  95,  99,&
         &167,  62,  62,  95,  95,  99,&
         &171,  52,  52,  52,  66,  52,&
         &172,  53,  53,  71,  71,  76,&
         &173,  56,  56,  71,  71,  76,&
         &174,  58,  58,  83,  83,  87,&
         &175,  58,  58,  83,  83,  87,&
         &176,  62,  62,  95,  95,  99,&
         &177,  62,  62,  95,  95,  99,&
         &181,  52,  52,  52,  66,  52,&
         &182,  53,  53,  71,  71,  76,&
         &183,  56,  56,  71,  71,  76,&
         &184,  58,  58,  83,  83,  87,&
         &185,  58,  58,  83,  83,  87,&
         &186,  62,  62,  95,  95,  99,&
         &187,  62,  62,  95,  95,  99/
    data ((COVRINI(I,J),I = 1,6),J = 114,162) /&
         &191,  52,  52,  52,  66,  52,&
         &192,  53,  53,  71,  71,  76,&
         &193,  56,  56,  71,  71,  76,&
         &194,  58,  58,  83,  83,  87,&
         &195,  58,  58,  83,  83,  87,&
         &196,  62,  62,  95,  95,  99,&
         &197,  62,  62,  95,  95,  99,&
         &201,  52,  52,  52,  66,  52,&
         &202,  53,  53,  71,  71,  76,&
         &203,  56,  56,  71,  71,  76,&
         &204,  58,  58,  83,  83,  87,&
         &205,  58,  58,  83,  83,  87,&
         &206,  62,  62,  95,  95,  99,&
         &207,  62,  62,  95,  95,  99,&
         &211,  52,  52,  52,  66,  52,&
         &212,  53,  53,  71,  71,  76,&
         &213,  56,  56,  71,  71,  76,&
         &214,  58,  58,  83,  83,  87,&
         &215,  58,  58,  83,  83,  87,&
         &216,  62,  62,  95,  95,  99,&
         &217,  62,  62,  95,  95,  99,&
         &221,  52,  52,  52,  66,  52,&
         &222,  53,  53,  71,  71,  76,&
         &223,  56,  56,  71,  71,  76,&
         &224,  58,  58,  83,  83,  87,&
         &225,  58,  58,  83,  83,  87,&
         &226,  62,  62,  95,  95,  99,&
         &227,  62,  62,  95,  95,  99,&
         &231,  52,  52,  52,  66,  52,&
         &232,  53,  53,  71,  71,  76,&
         &233,  56,  56,  71,  71,  76,&
         &234,  58,  58,  83,  83,  87,&
         &235,  58,  58,  83,  83,  87,&
         &236,  62,  62,  95,  95,  99,&
         &237,  62,  62,  95,  95,  99,&
         &241,  52,  52,  52,  66,  52,&
         &242,  53,  53,  71,  71,  76,&
         &243,  56,  56,  71,  71,  76,&
         &244,  58,  58,  83,  83,  87,&
         &245,  58,  58,  83,  83,  87,&
         &246,  62,  62,  95,  95,  99,&
         &247,  62,  62,  95,  95,  99,&
         &251,  52,  52,  52,  66,  52,&
         &252,  53,  53,  71,  71,  76,&
         &253,  56,  56,  71,  71,  76,&
         &254,  58,  58,  83,  83,  87,&
         &255,  58,  58,  83,  83,  87,&
         &256,  62,  62,  95,  95,  99,&
         &257,  62,  62,  95,  95,  99/
    data ((COVRINI(I,J),I = 1,6),J = 163,211) /&
         &261,  52,  52,  52,  66,  52,&
         &262,  53,  53,  71,  71,  76,&
         &263,  56,  56,  71,  71,  76,&
         &264,  58,  58,  83,  83,  87,&
         &265,  58,  58,  83,  83,  87,&
         &266,  62,  62,  95,  95,  99,&
         &267,  62,  62,  95,  95,  99,&
         &271,  52,  52,  52,  66,  52,&
         &272,  53,  53,  71,  71,  76,&
         &273,  56,  56,  71,  71,  76,&
         &274,  58,  58,  83,  83,  87,&
         &275,  58,  58,  83,  83,  87,&
         &276,  62,  62,  95,  95,  99,&
         &277,  62,  62,  95,  95,  99,&
         &281,  52,  52,  52,  66,  52,&
         &282,  53,  53,  71,  71,  76,&
         &283,  56,  56,  71,  71,  76,&
         &284,  58,  58,  83,  83,  87,&
         &285,  58,  58,  83,  83,  87,&
         &286,  62,  62,  95,  95,  99,&
         &287,  62,  62,  95,  95,  99,&
         &291,  52,  52,  52,  66,  52,&
         &292,  53,  53,  71,  71,  76,&
         &293,  56,  56,  71,  71,  76,&
         &294,  58,  58,  83,  83,  87,&
         &295,  58,  58,  83,  83,  87,&
         &296,  62,  62,  95,  95,  99,&
         &297,  62,  62,  95,  95,  99,&
         &301,  52,  52,  52,  66,  52,&
         &302,  53,  53,  71,  71,  76,&
         &303,  56,  56,  71,  71,  76,&
         &304,  58,  58,  83,  83,  87,&
         &305,  58,  58,  83,  83,  87,&
         &306,  62,  62,  95,  95,  99,&
         &307,  62,  62,  95,  95,  99,&
         &311,  52,  52,  52,  66,  52,&
         &312,  53,  53,  71,  71,  76,&
         &313,  56,  56,  71,  71,  76,&
         &314,  58,  58,  83,  83,  87,&
         &315,  58,  58,  83,  83,  87,&
         &316,  62,  62,  95,  95,  99,&
         &317,  62,  62,  95,  95,  99,&
         &321,  52,  52,  52,  66,  52,&
         &322,  53,  53,  71,  71,  76,&
         &323,  56,  56,  71,  71,  76,&
         &324,  58,  58,  83,  83,  87,&
         &325,  58,  58,  83,  83,  87,&
         &326,  62,  62,  95,  95,  99,&
         &327,  62,  62,  95,  95,  99/
    data ((COVRINI(I,J),I = 1,6),J = 212,218) /&
         &331,  52,  52,  52,  66,  52,&
         &332,  53,  53,  71,  71,  76,&
         &333,  56,  56,  71,  71,  76,&
         &334,  58,  58,  83,  83,  87,&
         &335,  58,  58,  83,  83,  87,&
         &336,  62,  62,  95,  95,  99,&
         &337,  62,  62,  95,  95,  99/

    !  THIS TABLE (FROM NICK CROOKSTON) SHOWS THE PLANT ASSOCIATIONS FOR
    !  EACH OF THE 92 PLANT ASSOCIATIONS OF THE SORNEC VARIANT. THE
    !  TREE SPECIES IS USED TO ASSIGN A DEFAULT COVER TYPE WHEN NO TREES
    !  ARE PRESENT. THE NUMBER AT THE END SHOWS MY INFERENCE ABOUT THE
    !  DEFAULT SPECIES

    !  1:{CDS612 PSME-ABCO/SYAL/LIBO}  3
    !  2:{CDS613 PSME-ABCO/SYAL/FORB}  3
    !  3:{CDS614 PSME-ABCO/SYAL/CARU}  3
    !  4:{CEM111 PIEN/CAEU}  8
    !  5:{CEM221 PIEN/EQAR-STRO}  8
    !  6:{CEM222 PIEN/CLUN}  8
    !  7:{CEM311 PIEN/VAOC2-FORB}  8
    !  8:{CEM312 PIEN/VAOC2/CAEU}  8
    !  9:{CLC111 PICO-PIAL/PELA}  7
    ! 10:{CLC112 PICO-PIAL/ARCO2}  7
    ! 11:{CLF111 PICO/FORB}  7
    ! 12:{CLG311 PICO/STOC-BASIN}  7
    ! 13:{CLG313 PICO/STOC-LUCA-LINU}  7
    ! 14:{CLG314 PICO/STOC-LUCA-PUM}  7
    ! 15:{CLG315 PICO/FRVI/FEID}  7
    ! 16:{CLG411 PICO/CAPE-LUCA-PUM}  7
    ! 17:{CLG412 PICO/CAPE-LUCA-PEEU}  7
    ! 18:{CLG413 PICO/CAPE-STOC-BASIN}  7
    ! 19:{CLG415 PICO/SIHY-CAPE}  7
    ! 20:{CLH111 PICO/POTR/FRVI}  7
    ! 21:{CLM111 PICO/CANE-ELGL-WET}  7
    ! 22:{CLM112 PICO/POPR}  7
    ! 23:{CLM113 PICO/CAEU}  7
    ! 24:{CLM114 PICO/CAAQ}  7
    ! 25:{CLM211 PICO/ARUV-PUM}  7
    ! 26:{CLM311 PICO/VAOC2-PUM}  7
    ! 27:{CLM312 PICO/VAOC2/CAEU}  7
    ! 28:{CLM313 PICO/SPDO-FORB}  7
    ! 29:{CLM314 PICO/SPDO/CAEU}  7
    ! 30:{CLM411 PICO/XETE-PUM}  7
    ! 31:{CLM911 PICO/PIEN/ELPA2}  7
    ! 32:{CLS112 PICO/ARTR-RHYO}  7
    ! 33:{CLS211 PICO/PUTR/STOC-PUM}  7
    ! 34:{CLS212 PICO/PUTR/CAPE-PUM}  7
    ! 35:{CLS213 PICO/PUTR/FORB-PUM}  7
    ! 36:{CLS214 PICO/PUTR/FEID-PUM}  7
    ! 37:{CLS215 PICO/RICE-PUTR/STOC-PUM}  7
    ! 38:{CLS216 PICO/PUTR-RHYO}  7
    ! 39:{CLS311 PICO/ARNE}  7
    ! 40:{CLS412 PICO/VASC-PUM}  7
    ! 41:{CLS413 PICO/VASC-FORB}  7
    ! 42:{CLS414 PICO/VASC/CAPE}  7
    ! 43:{CLS911 PICO/CEVE-ARPA-PUM}  7
    ! 44:{CMS111 TSME/VASC-DES}  5
    ! 45:{CPC211 PIPO-JUOC/CELE/FEID}  10
    ! 46:{CPF111 PIPO/WYMO}  10
    ! 47:{CPG212 PIPO/CAPE-FEID-LALA2}  10
    ! 48:{CPH311 PIPO-POTR/PONE}  10
    ! 49:{CPS111 PIPO/PUTR-ARTR/FEID}  10
    ! 50:{CPS112 PIPO/PUTR-ARTR/SIHY}  10
    ! 51:{CPS121 PIPO/ARTR/PONE}  10
    ! 52:{CPS211 PIPO/PUTR/FEID-PUM}  10
    ! 53:{CPS212 PIPO/PUTR/STOC-PUM}  10
    ! 54:{CPS213 PIPO/PUTR-ARPA/STOC-PUM}  10
    ! 55:{CPS214 PIPO/PUTR-ARPA/CAPE-PUM}  10
    ! 56:{CPS215 PIPO/PUTR/CAPE-PUM}  10
    ! 57:{CPS216 PIPO/PUTR/FEID-AGSP-PUM}  10
    ! 58:{CPS217 PIPO/PUTR-ARPA/FEID-PUM}  10
    ! 59:{CPS218 PIPO/PUTR/SIHY-RHYO}  10
    ! 60:{CPS311 PIPO/PUTR-CEVE/STOC-PUM}  10
    ! 61:{CPS312 PIPO/PUTR-CEVE/CAPE-PUM}  10
    ! 62:{CPS314 PIPO/PUTR-CEVE/FEID}  10
    ! 63:{CPS511 PIPO/SYAL-FLOOD}  10
    ! 64:{CRG111 ABMAS/CAPE} 9
    ! 65:{CRS111 ABMAS/ARNE} 9
    ! 66:{CRS112 ABMAS-TSME/ARNE/CAPE} 9
    ! 67:{CRS311 ABMAS/CACH/CHUM-CAPE} 9
    ! 68:{CWC111 ABCO-PIPO-CADE/AMAL} 4
    ! 69:{CWC211 ABCO/CEVE-CACH/PTAQ} 4
    ! 70:{CWC212 ABCO/CEVE-CACH/CARU} 4
    ! 71:{CWC213 ABCO/CEVE/CAPE-PTAQ} 4
    ! 72:{CWC215 ABCO-PSME-CEVE/ARUV} 4
    ! 73:{CWC311 ABCO-PICO/STOC-CAPE} 4
    ! 74:{CWC411 ABCO-PIPO-PILA/RIVI} 4
    ! 75:{CWC412 ABCO-PIPO-PILA/ARPA} 4
    ! 76:{CWC911 PIEN-BOTTOMS} 8
    ! 77:{CWF431 ABCO/CLUN} 4
    ! 78:{CWH111 ABCO/CEVE-CACH} 4
    ! 79:{CWH112 ABCO/CACH-PAMY/CHUM} 4
    ! 80:{CWH211 ABCO-PIPO-POTR/CAPE} 4
    ! 81:{CWM111 ABCO/ALTE} 4
    ! 82:{CWS112 ABCO/CEVE-ARPA-PUM} 4
    ! 83:{CWS113 ABCO/CEVE-ARPA/CAPE-PEEU} 4
    ! 84:{CWS114 ABCO/CEVE-PUM} 4
    ! 85:{CWS115 ABCO/CEVE/CAPE} 4
    ! 86:{CWS116 ABCO/CEVE/CEPR-FRVI} 4
    ! 87:{CWS117 ABCO-PIPO/ARPA/BERE} 4
    ! 88:{CWS312 ABCO/SYAL/FRVI} 4
    ! 89:{CWS313 ABCO-PIPO/SYAL/STJA} 4
    ! 90:{HQM121 POTR/ELGL} 7
    ! 91:{HQM411 POTR-PICO/SPDO/CAEU} 7
    ! 92:{HQS221 POTR/SYAL/ELGL} 7

    data COVINI /&
         &3,  3,  3,  8,  8,  8,  8,  8,  7,  7,&
         &7,  7,  7,  7,  7,  7,  7,  7,  7,  7,&
         &7,  7,  7,  7,  7,  7,  7,  7,  7,  7,&
         &7,  7,  7,  7,  7,  7,  7,  7,  7,  7,&
         &7,  7,  7,  5, 10, 10, 10, 10, 10, 10,&
         &10, 10, 10, 10, 10, 10, 10, 10, 10, 10,&
         &10, 10, 10,  9,  9,  9,  9,  4,  4,  4,&
         &4,  4,  4,  4,  4,  8,  4,  4,  4,  4,&
         &4,  4,  4,  4,  4,  4,  4,  4,  4,  24,&
         &24,  24 /

    data MYACT / 2521, 2548, 2553 /

    !  CHECK FOR DEBUG.

    call DBCHK (DEBUG,'FMCBA',5,ICYC)
    if (DEBUG) write(JOSTND,7) ICYC
    7 format(' ENTERING FMCBA CYCLE = ',I2)

    !  BEGIN ROUTINE.

    !  NEED TO ADD CALLS TO INSURE THAT THE STRCLASS KEYWORD
    !  IS ACTIVE WITH AT LEAST SILENT RUNNING ENABLED. IF IT
    !  ALREADY ACTIVE, DO NOTHING. OTHERWISE ENABLE WITH SILENT
    !  RUNNING

    !  ZERO OUT THE CUMMULATIVE VARIABLES

    OLDCOV = COVTYP
    COVTYP = 0
    TOTBA = 0.0
    PERCOV = 0.0

    !  LOOP THROUGH THE TREE LIST

    if (ITRN.gt.0) then

       do KSP = 1,CFG_MAXSP
          TBA(KSP) = 0.0
       end do

       do I = 1,ITRN
          if (FMPROB(I) .gt.0.0) then
             KSP = ISP(I)
             BA1 = 5.454153E-03 * (DBH(I))**2
             TBA(KSP) = TBA(KSP) + FMPROB(I) * 5.454153E-03 * (DBH(I))**2
          end if
          !         USE THIS LOOP TO ZERO THIS VARIABLE, FOR LACK OF A BETTER PLACE.
          CURKIL(I) = 0.0
       end do

       !  DETERMINE WHICH SPECIES HAS THE MOST BASAL AREA
       !  -> THAT WILL BE THE COVER TYPE

       BAMOST = 0.0
       do KSP = 1,CFG_MAXSP
          if (TBA(KSP) .gt. BAMOST) then
             BAMOST = TBA(KSP)
             COVTYP = KSP
          end if
          TOTBA = TOTBA + TBA(KSP)
       end do

       !  FIND PERCENT COVER (PERCOV) USING ALL TREES

       do I = 1,ITRN
          CW(I) = CRWDTH(I)
          CW(I) = CW(I)*CW(I)*3.1415927/4*FMPROB(I)
       end do
       call COVOLP(.false.,JOSTND,ITRN,IDUM,CW,PERCOV,&
            &CCCOEF)

    end if

    !     IF WE HAVE NO TREES (COVTYP=0) THEN WE MUST USE ONE OF THREE
    !     METHODS FOR DETERMINING THE DEFAULT COVER TYPE.
    !        1. ASSUME THAT THE COVER IS BASED ON LAST YEAR'S COVER BECAUSE
    !           IT IS THE LAST YEAR THAT WILL HAVE LEFT FUELS BEHIND, AND MAY
    !           DETERMINE THE TYPE OF SHRUBS THAT WILL REGENERATE.
    !        2. IF IT IS THE FIRST YEAR OF THE CYCLE, USE THE HABITAT TYPE
    !           (ITYPE) TO SET THE COVER TYPE.
    !        3. IF WE DON'T HAVE HABITAT TYPE (E.G., IN CA), JUST ASSUME THAT
    !           IT WAS A PP STAND, AND HOPE THAT TREES ARE PLANTED REALLY
    !           QUICKLY.

    if (COVTYP .eq.0) then
       if (IYR .gt. IY(1)) then
          COVTYP = OLDCOV
       else if ((ITYPE .gt.0) .and.&
            &((KODFOR.ge.600.and. KODFOR.lt.700) .or. KODFOR.eq.799)) then
          COVTYP = COVINI(ITYPE)
       else
          COVTYP = 10
       end if
    end if

    !     USE COVER TYPE TO FIND THE LIVE FUELS: HERBS/SHRUBS & INITIAL CWD.
    !     BEGIN...
    !     CALCULATE THE INDEX: DOMINANT SPECIES INDX * 10 + OTTMAR STRUCTURAL STAGE.
    !     USE THAT INDEX TO FIND THE APPROPRIATE MODEL. SPECIAL CONSIDERATIONS:
    !      -> COVERTYPE=2 USES COVERTYPE=1 DATA STRUCTURES
    !      -> THE 0-6 STRUCTURAL CLASSES RESULTING FROM SSTAGE ARE MAPPED TO
    !         THE 7 STRUCTURAL STAGES OF OTTMAN AS FOLLOWS:

    !     OTTMAR  SSTAGE
    !     1       0                                (BARE GROUND)
    !     1       1                                 STAND INITIATION
    !     2       2       PERCOV <  60              STEM EXCLUSION, OPEN CANOPY
    !     3       2       PERCOV >= 60              STEM EXCLUSION, CLOSED CANOPY
    !     4       3                                 UNDERSTORY REINITIATION
    !     5       4                                 YOUNG FOREST, SINGLE STRATUM
    !     6       5                                 OLD FOREST, SINGLE STRATUM
    !     7       6                                 OLD FOREST, MULTISTRATA

    !     COVER TYPE IS THE DOMINANT SPECIES, WITH 2 (SUGAR PINE) USING 1 (WHITE PINE)

    ISPX = COVTYP
    if (ISPX .eq.2) ISPX = 1

    !  USE THE 'NO LOGGING APPARENT' MODEL BY DEFAULT

    ILOGMOD = 1

    !     RESOLVE CASES WHERE SSTAGE=0 OR SSTAGE=2
    !     NOTE THAT ROGER OTTMAR SAYS IT MAY BE MORE COMPLEX THAN THIS
    !     SEOC IS MOISTURE-LIMITED
    !     SECC IS LIGHT LIMITED

    call FMSSTAGE(TPAMIN,CCMIN,PCTSMX,SAWDBH,SSDBH,GAPPCT,IFMST,X3,&
         &FMPROB,FMICR)

    ISSX = IFMST
    if (ISSX .eq.0) then
       ISSX = 1
       ILOGMOD = 2
    else if (ISSX .eq.2) then
       if (PERCOV .ge.60.0) ISSX = 3
    end if

    ISPX = ISPX * 10 + ISSX

    !  USE THE ISPX INDEX TO FIND THE FCC MODEL APPROPRIATE TO THE COVER
    !  AND STRUCTURAL STAGE. THIS CAN BE USED FOR LIVE FUELS AND FOR THE
    !  INITIAL VALUES OF THE CWD COMPONENTS. NOTE THAT THE SELECTION OF
    !  ILOGMOD COULD BE DYNAMIC, OR UNDER USER CONTROL.

    IMODX = 0
    do I = 1, 218
       if (COVRINI(1,I) .eq. ISPX) then
          IMODX = COVRINI(ILOGMOD+1,I)
          goto 90
       end if
    end do
    90 continue

    !  USE THE FCC MODEL TO LOAD THE APPROPRIATE DATA. IF IPOSN=0 THEN
    !  NO MATCH WAS FOUND, AND THE DEFAULT - INITIAL VALUES ALL ZERO -
    !  WILL TAKE EFFECT.

    IPOSN = 0
    if (IMODX .gt.0) then
       do I = 1, 43
          if (NINT(FUELINI(1,I)) .eq. IMODX) then
             IPOSN = I
             goto 91
          end if
       end do
    end if
    91 continue

    ! NOW USE IMODX (THE FCC MODEL NUMBER) TO COPY THE RELEVANT FUEL DATA

    if (IPOSN .eq.0) then
       FLIVE(1) = 0.
       FLIVE(2) = 0.
       do I = 1,MXFLCL
          STFUEL(I,2) = 0.
       end do
    else

       !     FIDDLING WITH INITIALIZATION OF FUEL CLASSES 4-6 IS THE RESULT OF
       !     THE DIFFERENT DIAMETER BREAKPOINTS FOR THIS MODEL COMPARED TO THE
       !     DEFINITIONS USED FOR THE INITIALIZATION DATA.

       FLIVE(1) = FUELINI(2,IPOSN)
       FLIVE(2) = FUELINI(3,IPOSN)
       STFUEL(1,2) = FUELINI(4,IPOSN)
       STFUEL(2,2) = FUELINI(5,IPOSN)
       STFUEL(3,2) = FUELINI(6,IPOSN)
       STFUEL(4,2) = FUELINI(7,IPOSN) * (2./ 3.)
       STFUEL(5,2) = FUELINI(7,IPOSN) * (1./ 3.) +&
            &FUELINI(8,IPOSN) * (3./11.)
       STFUEL(6,2) = FUELINI(8,IPOSN) * (8./11.) +&
            &FUELINI(9,IPOSN) !gt 20" material from the FCCS is thrown
       !                                     into the 12 - 20" class (the old gt 12" class)
       STFUEL(7,2) = 0 ! this is zero instead of FUELINI(9,IPOSN) so that
       !                        folks with old databases with the fuel_gt_12 column
       !                        filled in won't get extra large fuel added in when
       !                        the fuels are initialized.
       STFUEL(8,2) = FUELINI(10,IPOSN)
       STFUEL(9,2) = FUELINI(11,IPOSN)
       STFUEL(10,2) = FUELINI(12,IPOSN)
       STFUEL(11,2) = FUELINI(13,IPOSN)
    end if
    do I = 1,MXFLCL
       STFUEL(I,1) = 0.
    end do

    if (DEBUG) write(JOSTND,8) COVTYP,ISSX,PERCOV,IMODX,FLIVE
    8 format(' IN FMCBA, COVTYP=',I3,' STRCLS=',I3,&
         &' PERCOV=',F6.3,' FCC=',I3,' FLIVE=',2F6.3)

    !     INITIALIZE THE DEAD FUELS ONLY FOR THE FIRST YEAR OF THE SIMULATION

    if (IYR .ne. IY(1)) return

    !       *** SPECIAL CODE FOR SO-FFE DECAY RATES ***
    !       *** NORMALLY IN *FMVINIT*               ***

    !       MODIFY DECAY RATES IF THE FOREST CODE INDICATES A
    !       CALIFORNIA SETTING; OTHERWISE THE DEFAULT OREGON
    !       RATE WILL BE USED

    if ((KODFOR .ge.500.and. KODFOR .lt.600)&
         &.or. KODFOR .eq.701) then
       DKRT(1,1) = 0.025 ! < 0.25" - California
       DKRT(2,1) = 0.025 ! 0.25 - 1"
       DKRT(3,1) = 0.025 ! 1 - 3"
       DKRT(4,1) = 0.0125 ! 3 - 6"
       DKRT(5,1) = 0.0125 ! 6 - 12"
       DKRT(6,1) = 0.0125 ! 12 - 20"
       DKRT(7,1) = 0.0125 ! 20 - 35"
       DKRT(8,1) = 0.0125 ! 35 - 50"
       DKRT(9,1) = 0.0125 ! > 50"

       do I = 1,9
          do J = 2,4
             DKRT(I,J) = DKRT(I,1) ! map to all 4 classes
          end do
       end do

    else ! Oregon

       !     DECAY RATES BASED ON WORKSHOP RESULTS FOR KIM MELLEN-MCLEAN'S CWD MODEL
       !     FIRST BASE RATES ARE SET (BY DECAY RATE CLASS) AND THEN THEY ARE ADJUSTED
       !     BASED ON HABITAT TYPE (TEMPERATURE AND MOISTURE CATEGORY)

       DKRT(1,1) = 0.076 ! < 0.25"
       DKRT(2,1) = 0.076 ! 0.25 - 1"
       DKRT(3,1) = 0.076 ! 1 - 3"
       DKRT(4,1) = 0.019 ! 3 - 6"
       DKRT(5,1) = 0.019 ! 6 - 12"
       DKRT(6,1) = 0.019 ! 12 - 20"
       DKRT(7,1) = 0.019 ! 20 - 35"
       DKRT(8,1) = 0.019 ! 35 - 50"
       DKRT(9,1) = 0.019 !  > 50"

       DKRT(1,2) = 0.081 ! < 0.25"
       DKRT(2,2) = 0.081 ! 0.25 - 1"
       DKRT(3,2) = 0.081 ! 1 - 3"
       DKRT(4,2) = 0.025 ! 3 - 6"
       DKRT(5,2) = 0.025 ! 6 - 12"
       DKRT(6,2) = 0.025 ! 12 - 20"
       DKRT(7,2) = 0.025 ! 20 - 35"
       DKRT(8,2) = 0.025 ! 35 - 50"
       DKRT(9,2) = 0.025 !  > 50"

       DKRT(1,3) = 0.090 ! < 0.25"
       DKRT(2,3) = 0.090 ! 0.25 - 1"
       DKRT(3,3) = 0.090 ! 1 - 3"
       DKRT(4,3) = 0.033 ! 3 - 6"
       DKRT(5,3) = 0.033 ! 6 - 12"
       DKRT(6,3) = 0.033 ! 12 - 20"
       DKRT(7,3) = 0.033 ! 20 - 35"
       DKRT(8,3) = 0.033 ! 35 - 50"
       DKRT(9,3) = 0.033 !  > 50"

       DKRT(1,4) = 0.113 ! < 0.25"
       DKRT(2,4) = 0.113 ! 0.25 - 1"
       DKRT(3,4) = 0.113 ! 1 - 3"
       DKRT(4,4) = 0.058 ! 3 - 6"
       DKRT(5,4) = 0.058 ! 6 - 12"
       DKRT(6,4) = 0.058 ! 12 - 20"
       DKRT(7,4) = 0.058 ! 20 - 35"
       DKRT(8,4) = 0.058 ! 35 - 50"
       DKRT(9,4) = 0.058 !  > 50"

       TEMP = SOHMC(ITYPE)
       MOIST = SOWMD(ITYPE)

       do I = 1,9
          do J = 1,4
             if (I .le.3) then
                K = 1
             else if (I .le.5) then
                K = 2
             else
                K = 3
             end if
             DKRT(I,J) = DKRT(I,J)*DKRADJ(TEMP,MOIST,K)
             if (DKRT(I,J) .gt.1.0) DKRT(I,J) = 1.0
          end do
       end do

       !       adjust the decay rates if smaller wood is decaying more slowly than larger wood.
       !       in this case, bump up the decay rate of the smaller wood to that of the larger wood.

       do I = 9,2,-1
          do J = 1,4
             if ((DKRT(I,J)-DKRT(I-1,J)) .gt.0) then
                DKRT(I-1,J) = DKRT(I,J)
             end if
          end do
       end do

    end if

    !     THESE RATES ARE THE SAME FOR CA AND OR

    do J = 1,4
       DKRT(10,J) = 0.5 ! litter loss/yr
       DKRT(11,J) = 0.002 !   duff loss/yr
       do I = 1,MXFLCL
          PRDUFFT(I,J) = 0.02
       end do
    end do

    !     COPY TEMPORARY VALUES INTO WORKING ARRAYS THAT
    !     HAVEN'T BEEN MODIFIED BY KEYWORDS
    !     ONLY DO THIS IF DURING THE NORMAL CALL, NOT FROM SVSTART
    !     ALSO CHECK THE VALUE OF DKR.  IF THE DECAY RATES HAVE NOT BEEN
    !     SET BY THE USER WITH FUELDCAY, THEY SHOULD BE SET TO -1.  UNLESS THE
    !     FUELMULT KEYWORD WAS USED - IN THIS CASE DKR IS -1*THE MULTIPLIER ENTERED.
    !     IF FUELMULT WAS USED, USE THE MULTIPLIER WITH THE DEFAULT RATES.

    if ( ISWTCH .ne.1 ) then
       do I = 1,MXFLCL
          do J = 1,4
             if (DKR(I,J) .lt.0.0) then
                if ((DKR(I,J).gt.-1.01) .and. (DKR(I,J).lt.-0.99)) then
                   DKR(I,J) = DKRT(I,J)
                else
                   DKR(I,J) = -1*DKR(I,J)*DKRT(I,J)
                end if
             end if
          end do
       end do
       do I = 1,MXFLCL
          do J = 1,4
             if (PRDUFF(I,J) .lt.0.0) PRDUFF(I,J) = PRDUFFT(I,J)
             TODUFF(I,J) = DKR(I,J) * PRDUFF(I,J)
          end do
       end do
    end if

    entry SNGCOE_SO

    !       ENTRY POINT FOR SETTING SNAGFALL/DECAY PARAMETERS WHEN FFE
    !       IS NOT ACTIVE. CALLED FROM SVSTART.

    !       *** SPECIAL CODE FOR SO-FFE SNAG DYNAMICS ***
    !       *** NORMALLY IN *FMVINIT*                 ***

    !     DEFAULT SNAG RATE PARAMETERS ARE SET RELATIVE TO THE VALUES FOR
    !     PP (SPECIES 10), WHICH WAS ORIGINALLY IN THE 'MEDIUM' SPECIES
    !     GROUP.

    !     SO DOC SAYS IC (6) SHOULD INCLUDE SNOW BREAKAGE; NOT IN YET
    !     SO DOC SAYS EASTSIDE PINE DOESN'T BREAK. ASSUME HERE THAT IS PP
    !     AND THAT THE BREAKAGE RATE IS SUCH THAT IT WILL TAKE 100 YEARS TO
    !     GET TO 50% HEIGHT LOSS. ALL SNAGS WILL HAVE FALLEN IN THAT TIME
    !     ANYWAYS.

    if ((KODFOR .ge.500.and. KODFOR .lt.600)&
         &.or. KODFOR .eq.701) then
       do I = 1,CFG_MAXSP ! CALIFORNIA
          select case (I)

             ! white, sugar, lodgepole & ponderosa pine
             ! mountain hemlock, whitebark pine, western hemlock
             ! all hardwoods
          case (1,2,7,10,5,16,19,21:31,33)
             if (ALLDWN(I) .lt.0.0)  ALLDWN(I) = 100.0
             if (FALLX(I)  .lt.0.0)  FALLX(I) = 1.235

             ! Douglas-fir, white fir,grand fir, pacific silver fir
             ! Engelmann spruce, red fir,subalpine fir, noble fir
             ! western larch, other softwoods
          case (3,4,8,9,12:15,17,32)
             if (ALLDWN(I) .lt.0.0)  ALLDWN(I) = 100.0
             if (FALLX(I)  .lt.0.0)  FALLX(I) = 0.882

             ! incense cedar, western redcedar, pacific yew
          case (6,18,20)
             if (ALLDWN(I) .lt.0.0)  ALLDWN(I) = 100.0
             if (FALLX(I)  .lt.0.0)  FALLX(I) = 0.687

             ! juniper
          case (11)
             if (ALLDWN(I) .lt.0.0)  ALLDWN(I) = 150.0
             if (FALLX(I)  .lt.0.0)  FALLX(I) = 0.687
          end select

          !         HARD SNAGS NEVER BECOME SOFT. HEIGHT LOSS IS THE SAME FOR ALL SPP
          !         HEIGHT LOSS CEASES FOR THE LAST 50% (USED TO BE SET BY HTR2, CHANGED FEB 2002)

          if (DECAYX(I) .lt.0.0) DECAYX(I) = 999.0

          if (HTX(I,1)  .lt.0.0) HTX(I,1) = 1.0
          if (HTX(I,3)  .lt.0.0) HTX(I,3) = 1.0
          if (HTX(I,2)  .lt.0.0) HTX(I,2) = 0.0
          if (HTX(I,4)  .lt.0.0) HTX(I,4) = 0.0

       end do

       if (PBSOFT .lt.0.0) PBSOFT = 1.0
       if (PBSMAL .lt.0.0) PBSMAL = 0.9

    else

       do I = 1,CFG_MAXSP ! OREGON
          select case (I)

             ! white pine, sugar pine, Douglas-fir, whitebark pine
             ! western larch, other softwoods
          case (1,2,3,16,17,32)
             if (ALLDWN(I) .lt.0.0)  ALLDWN(I) = 110.
             if (DECAYX(I) .lt.0.0)  DECAYX(I) = 1.0
             if (FALLX(I)  .lt.0.0)  FALLX(I) = 1.0
             do J = 1,4
                if (HTX(I,J) .lt.0.0) HTX(I,J) = 1.0
             end do

             ! white fir, grand fir, mountain hemlock, incense cedar
             ! lodgepole pine, Engelmann spruce, red fir, subalpine fir
             ! pacific silver fir, noble fir, western redcedar,
             ! western hemlock, pacific yew, all hardwoods
          case (4,5,6,7,8,9,12:15,18:31,33)
             if (ALLDWN(I) .lt.0.0)  ALLDWN(I) = 90.
             if (DECAYX(I) .lt.0.0)  DECAYX(I) = 1.0
             if (FALLX(I)  .lt.0.0)  FALLX(I) = 1.0
             do J = 1,4
                if (HTX(I,J) .lt.0.0) HTX(I,J) = 1.0
             end do

             ! ponderosa pine
          case (10)
             if (ALLDWN(I) .lt.0.0)  ALLDWN(I) = 100.
             if (DECAYX(I) .lt.0.0)  DECAYX(I) = 1.0
             if (FALLX(I)  .lt.0.0)  FALLX(I) = 1.0
             do J = 1,4
                if (HTX(I,J) .lt.0.0) HTX(I,J) = 1.0
             end do

             ! juniper
          case (11)
             if (ALLDWN(I) .lt.0.0)  ALLDWN(I) = 100.
             if (DECAYX(I) .lt.0.0)  DECAYX(I) = 1.0
             if (FALLX(I)  .lt.0.0)  FALLX(I) = 1.0
             do J = 1,4
                if (HTX(I,J) .lt.0.0) HTX(I,J) = 1.0
             end do

          end select
       end do

       if (PBSOFT .lt.0.0) PBSOFT = 0.0
       if (PBSMAL .lt.0.0) PBSMAL = 0.0

    end if

    ! set whether each species is a softwood or not

    do I = 1,CFG_MAXSP
       select case (I)
       case (1:20,32)
          LSW(I) = .true.
       case (21:31,33)
          LSW(I) = .false.
       end select
    end do

    !       RETURN FOR SNGCOE ENTRY POINT (FFE NOT ACTIVE)

    if ( .not. LFMON ) return

    !       *** SPECIAL CODE FOR SO-FFE DEAD CROWN DYNAMICS ***
    !       *** NORMALLY IN *FMVINIT*                       ***

    !       TFALL() - TIME TO FALL FOR DEAD CROWN COMPONENTS. THIS VARIABLE
    !       IS NOT UNDER USER-CONTROL BUT MIGHT BE SOMEDAY.
    !       [LITTERFALL AND SMALL TWIG FALL VALUES CHANGED 2/97. SB&ER]
    !       TFALL INDEXING USES CROWNW() DIMENSIONS, I.E.

    !       0 :  FOLIAGE
    !       1 : <0.25"
    !       2 :  0.25" -   1"
    !       3 :  1"    -   3"
    !       4 :  3"    -   6"
    !       5 :  6"    -  12"

    !       IF THE VALUE OF TFALL(I,-) IS LARGER THAN 20, PARAMETER TFMAX IN
    !       **FMPARM.F77** MUST BE ADJUSTED TO EQUAL THE NEW VALUE, AND LOOPS
    !       INVOLVING THE VALUE (SEE FMSCRO) MUST BE RE-EXAMINED TO INSURE
    !       THAT THEY BEHAVE PROPERLY.

    !       FINE DEAD FOLIAGE DIFFERS BETWEEN CA AND OR

    if ((KODFOR .ge.500.and. KODFOR .lt.600)&
         &.or. KODFOR .eq.701) then
       do I = 1, CFG_MAXSP !! CALIFORNIA
          TFALL(I,0) = 3.0
          TFALL(I,1) = 10.0
          TFALL(I,2) = 15.0
       end do
    else
       do I = 1, CFG_MAXSP !! OREGON
          TFALL(I,0) = 2.0
          TFALL(I,1) = 5.0
          TFALL(I,2) = 5.0
       end do
    end if

    !       DEAD INCENSE-CEDAR FOLIAGE DROPS IN ONE YR

    TFALL(6,0) = 1.0

    !       DEAD LARCH AND HARDWOOD FOLIAGE DROPS IN ONE YR

    TFALL(17,0) = 1.0
    do I = 21,31
       TFALL(I,0) = 1.0
    end do
    TFALL(33,0) = 1.0

    !       LARGER DEAD FOLIAGE IS IDENTICAL FOR CA AND OR

    do I = 1,CFG_MAXSP
       select case (I)

          ! white pine, sugar pine, Douglas-fir
          ! white fir, mountain hemlock
          ! lodgepole pine, red fir,
          ! juniper, grand fir, subalpine fir, pacific silver fir,
          ! noble fir, whitebark pine, western larch,
          ! western hemlock, all hardwoods, other softwoods
       case (1,2,3,4,5,7,9,11,12:17,19,21:33)
          TFALL(I,3) = 15.0

          ! incense-cedar, western redcedar, pacific yew
       case (6,18,20)
          TFALL(I,3) = 20.0

          ! Engelmann spruce, ponderosa pine
       case (8,10)
          TFALL(I,3) = 10.0

       end select

       do J = 4,5
          TFALL(I,J) = TFALL(I,3)
       end do

       !         DEAD LEAF FALL CANNOT BE > LIVE

       TFALL(I,0) = MIN(TFALL(I,0), LEAFLF(I))

       !         TFALL(I,3) CANNOT BE < TFALL(I,2)

       if (TFALL(I,2) .gt. TFALL(I,3)) then
          TFALL(I,2) = TFALL(I,3)
       end if

    end do

    !       *** END OF SPECIAL SO-FFE INITIALIZATION ***
    !       *** SECTION                              ***

    !       CHANGE THE INITIAL FUEL LEVELS BASED ON PHOTO SERIES INFO INPUT

    call OPFIND(1,MYACT(2),J)
    if (J .gt.0) then
       call OPGET(J,2,JYR,IACTK,NPRM,PRMS)
       if ((PRMS(1) .ge.0) .and. (PRMS(2) .ge.0)) then
          call FMPHOTOVAL(NINT(PRMS(1)), NINT(PRMS(2)), FOTOVAL,&
               &FOTOVALS)

          do I = 1, MXFLCL
             if (FOTOVAL(I) .ge.0) STFUEL(I,2) = FOTOVAL(I)
             if (I .le.9) STFUEL(I,1) = FOTOVALS(I)
          end do

          !           IF FOTOVAL(1) IS NEGATIVE, THEN AN INVALID CODE WAS ENTERED.
          !           DON'T MARK EVENT DONE IF THIS IS A CALL FROM SVSTART--WILL
          !           NEED TO REPROCESS EVENT WHEN CALLED FROM FMMAIN.

          if (FOTOVAL(1).ge.0.and. ISWTCH.ne.1) call OPDONE(J,IYR)

       else
          WRITE (JOSTND,"(/1X,'*** FFE MODEL WARNING: INCORRECT ',    &
               &      'PHOTO REFERENCE OR PHOTO CODE ENTERED.  BOTH FIELDS ARE ', &
               &      'REQUIRED.',/1X)")
          call RCDSET (2,.true.)
       end if
    end if

    !       ASSUME THE FUELS ARE UNPILED.
    !       CHANGE THE INITIAL FUEL LEVELS BASED ON INPUT FROM THE USER
    !       FIRST DO FUELHARD (FUELINIT) THEN FUELSOFT

    call OPFIND(1,MYACT(1),J)
    if (J .gt.0) then
       call OPGET(J,12,JYR,IACTK,NPRM,PRMS)
       if (PRMS(2) .ge.0) STFUEL(3,2) = PRMS(2)
       if (PRMS(3) .ge.0) STFUEL(4,2) = PRMS(3)
       if (PRMS(4) .ge.0) STFUEL(5,2) = PRMS(4)
       if (PRMS(5) .ge.0) STFUEL(6,2) = PRMS(5)
       if (PRMS(6) .ge.0) STFUEL(10,2) = PRMS(6)
       if (PRMS(7) .ge.0) STFUEL(11,2) = PRMS(7)
       if (PRMS(8) .ge.0) STFUEL(1,2) = PRMS(8)
       if (PRMS(9) .ge.0) STFUEL(2,2) = PRMS(9)
       if (PRMS(1) .ge.0) then
          if ((PRMS(8) .lt.0) .and. (PRMS(9) .lt.0)) then
             STFUEL(1,2) = PRMS(1) * 0.5
             STFUEL(2,2) = PRMS(1) * 0.5
          end if
          if ((PRMS(8) .lt.0) .and. (PRMS(9) .ge.0)) then
             STFUEL(1,2) = MAX(PRMS(1) - PRMS(9),0.)
          end if
          if ((PRMS(8) .ge.0) .and. (PRMS(9) .lt.0)) then
             STFUEL(2,2) = MAX(PRMS(1) - PRMS(8),0.)
          end if
       end if
       if (PRMS(10) .ge.0) STFUEL(7,2) = PRMS(10)
       if (PRMS(11) .ge.0) STFUEL(8,2) = PRMS(11)
       if (PRMS(12) .ge.0) STFUEL(9,2) = PRMS(12)

       !         DON'T MARK EVENT DONE IF THIS IS A CALL FROM SVSTART--WILL
       !         NEED TO REPROCESS EVENT WHEN CALLED FROM FMMAIN.

       if ( ISWTCH .ne.1 ) call OPDONE(J,IYR)

    end if

    call OPFIND(1,MYACT(3),J)
    if (J .gt.0) then
       call OPGET(J,9,JYR,IACTK,NPRM,PRMS)
       if (PRMS(1) .ge.0) STFUEL(1,1) = PRMS(1)
       if (PRMS(2) .ge.0) STFUEL(2,1) = PRMS(2)
       if (PRMS(3) .ge.0) STFUEL(3,1) = PRMS(3)
       if (PRMS(4) .ge.0) STFUEL(4,1) = PRMS(4)
       if (PRMS(5) .ge.0) STFUEL(5,1) = PRMS(5)
       if (PRMS(6) .ge.0) STFUEL(6,1) = PRMS(6)
       if (PRMS(7) .ge.0) STFUEL(7,1) = PRMS(7)
       if (PRMS(8) .ge.0) STFUEL(8,1) = PRMS(8)
       if (PRMS(9) .ge.0) STFUEL(9,1) = PRMS(9)

       !         DON'T MARK EVENT DONE IF THIS IS A CALL FROM SVSTART--WILL
       !         NEED TO REPROCESS EVENT WHEN CALLED FROM FMMAIN.

       if ( ISWTCH .ne.1 ) call OPDONE(J,IYR)

    end if

    !     DIVIDE THE FUELS INTO DECAY CLASSES ACCORDING TO THE RELATIVE AMOUNTS
    !     OF BASAL AREA IN THE STAND.

    do ISZ = 1,MXFLCL
       if (TOTBA .gt.0.0) then
          do KSP = 1,CFG_MAXSP
             if (TBA(KSP) .gt.0.0) then
                do J = 1,2
                   PRCL = TBA(KSP) / TOTBA
                   IDC = DKRCLS(KSP)
                   ADD = PRCL * STFUEL(ISZ,J)
                   CWD(1,ISZ,J,IDC) = CWD(1,ISZ,J,IDC) + ADD
                end do
             end if
          end do
       else
          IDC = DKRCLS(COVTYP)
          do J = 1,2
             CWD(1,ISZ,J,IDC) = CWD(1,ISZ,J,IDC) + STFUEL(ISZ,J)
          end do
       end if
    end do

    !     IN FIRST YEAR, SET C-REPORTING REGION FOR FOREST CODES IN CALIFORNIA
    if ((KODFOR .ge.500.and. KODFOR .lt.600)&
         &.or. KODFOR .eq.701) ICHABT = 2

    return
  end subroutine FMCBA_SO

end module FMCBA_SO_MOD
