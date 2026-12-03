!==============================================!
!   Estimate regeneration germination delays   !
!==============================================!
! EM $Id$
! EM implementation of ESDLAY (SP09 + MOD14), renamed ESDLAY_EM. The EM
! BINDIMPL routine binds it to the dispatcher in dispatch/esdlay_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module ESDLAY_EM_MOD
  use NATIVE_EXTENTS_MOD, only: MAXSP_TABLE => MAXSP_EM
  implicit none
  private
  public :: ESDLAY_EM

contains

  subroutine ESDLAY_EM (ISPE,IAS,DRAW,DELAY)
    implicit none

    !     CONTAINS WEIBULL MAXIMUM LIKLIHOOD FUNCTIONS FOR DETERMINING
    !     THE NUMBER OF YEARS BETWEEN LAST PLOT DISTURBANCE AND
    !     GERMINATION OF BEST TREES.

    ! Common blocks
    include 'PRGPRM.f90'
    include 'ESCOMN.f90'
    include 'ESCOM2.f90'

    ! Variables
    real    :: BSUB(3,MAXSP),CSUB(3,MAXSP),BBW(3,4),CBW(3,4),BADV(2,MAXSP),CADV(2,MAXSP),BBW1(2,4),&
         &CBW1(2,4),BBW2(2,4),CBW2(2,4)
    real    :: DELAY,DRAW,BB,CC
    integer :: IAS,ISPE,IT,IBW,IB,IBAA,I

    !  SPECIES ORDER:
    !   1=WB,  2=WL,  3=DF,  4=LM,  5=LL,  6=RM,  7=LP,  8=ES,
    !   9=AF, 10=PP, 11=GA, 12=AS, 13=CW, 14=BA, 15=PW, 16=NC,
    !  17=PB, 18=OS, 19=OH

    !  SPECIES EXPANSION
    !  LM USES IE LM (ORIGINALLY FROM TT VARIANT)
    !  LL USES IE AF (ORIGINALLY FROM NI VARIANT)
    !  RM USES IE JU (ORIGINALLY FROM UT VARIANT)
    !  AS,PB USE IE AS (ORIGINALLY FROM UT VARIANT)
    !  GA,CW,BA,PW,NC,OH USE IE CO (ORIGINALLY FROM CR VARIANT)

    !     PLOT AGE (YRS): 2 THRU 7   8 THRU 12   13 THRU 20

    data BSUB(:,1:MAXSP_TABLE)/      3.52946,   7.62339,    12.79801,&
         &5.23792,   7.38005,    10.42350,&
         &4.34376,   6.55916,     9.16226,&
         &0.,        0.,          0.,&
         &3.45725,   6.34975,     8.65545,&
         &0.,        0.,          0.,&
         &5.33757,   6.78727,     9.45827,&
         &5.36466,   7.44468,     9.69507,&
         &3.45725,   6.34975,     8.65545,&
         &3.81610,   5.74622,     9.36345,&
         &21*0.0,&
         &4.33094,   6.30802,     8.63060,&
         &3*0.0/
    data BBW/       4.01218,   5.86172,    10.61297,&
         &3.67409,   6.12256,     8.74195,&
         &5.92251,   8.62548,     8.76074,&
         &4.11555,   6.19124,     8.82962/

    !     PLOT AGE (YRS): 3 THRU 7   8 THRU 12   13 THRU 20

    data CSUB(:,1:MAXSP_TABLE)/      1.71621,   2.72466,     3.98359,&
         &3.11598,   3.04038,     2.87196,&
         &2.33194,   2.63560,     2.21663,&
         &0.,        0.,          0.,&
         &2.06804,   2.79933,     2.28687,&
         &0.,        0.,          0.,&
         &4.16994,   3.59937,     2.39138,&
         &2.89777,   2.80504,     3.27745,&
         &2.06804,   2.79933,     2.28687,&
         &3.01975,   2.09376,     1.80925,&
         &21*0.,&
         &1.97408,   2.35053,     2.00997,&
         &3*0./
    data CBW/       2.16561,   2.16010,     2.44953,&
         &2.19139,   2.38522,     2.03146,&
         &3.31325,   5.21269,     2.30270,&
         &1.98007,   2.84149,     2.46665/

    !     OVERSTORY BA:  0 TO 25  26+ SQ.FT./A.
    !     NO BUDWORM BEFORE HARVEST

    data BADV(:,1:MAXSP_TABLE)/    6.699826, 13.431179,&
         &9.768223, 27.100242,&
         &13.121021, 22.186540,&
         &0.,        0.,&
         &21.962337, 32.176727,&
         &0.,        0.,&
         &7.358880, 32.955809,&
         &13.990273, 21.779362,&
         &21.962337, 32.176727,&
         &8.986115, 10.312660,&
         &14*0.,&
         &13.604594, 19.605485,&
         &2*0.0/

    !     BUDWORM 1-3 YEARS BEFORE HARVEST

    data BBW1/   16.856252, 18.601097,&
         &11.393035, 19.994331,&
         &8.388204, 18.023409,&
         &20.207660, 30.052681/

    !     BUDWORM 4-5 YEARS BEFORE HARVEST

    data BBW2/   18.833076, 17.660965,&
         &16.154050, 13.936793,&
         &10.587442, 16.554662,&
         &25.512363, 20.555202/

    !     NO BUDWORM BEFORE HARVEST

    data CADV(:,1:MAXSP_TABLE)/    1.262533,  1.279302,&
         &1.152577,  1.319692,&
         &1.043254,  1.215651,&
         &0.,        0.,&
         &1.101266,  1.317022,&
         &0.,        0.,&
         &0.912295,  1.230540,&
         &1.051296,  1.416222,&
         &1.101266,  1.317022,&
         &1.068472,  1.470405,&
         &14*0.,&
         &1.267057,  1.287445,&
         &2*1.0/

    !     BUDWORM 1-3 YEARS BEFORE HARVEST

    data CBW1/    1.165449,  1.182513,&
         &1.137030,  1.355774,&
         &1.332778,  1.502281,&
         &1.660504,  1.832537/

    !     BUDWORM 4-5 YEARS BEFORE HARVEST

    data CBW2/    1.307195,  1.938481,&
         &1.330297,  1.311782,&
         &1.470496,  1.207402,&
         &1.871949,  1.248784/

    IT = 1
    if (TIME.gt.7.5.and.TIME.lt.12.5) IT = 2
    if (TIME.gt.12.5) IT = 3
    IBW = INT(BWB4+BWAF+0.5)
    IB = 1
    if (IBW.gt.2) IB = 2
    IBAA = 1
    if (BAA.gt.25.5) IBAA = 2
    if (IAS.eq.2) go to 20

    !     ADVANCED REGENERATION

    BB = BADV(IBAA,ISPE)
    CC = CADV(IBAA,ISPE)
    if (BWB4.lt.0.5) go to 40
    if (ISPE.ne.3.and. ISPE.ne.8.and. ISPE.ne.9)&
         &go to 40
    if (ISPE.eq.3) I = 1
    if (ISPE.eq.8) I = 3
    if (ISPE.eq.9) I = 4
    if (BWB4.gt.3.5) go to 45
    BB = BBW1(IBAA,I)
    CC = CBW1(IBAA,I)
    go to 40
    45 continue
    BB = BBW2(IBAA,I)
    CC = CBW2(IBAA,I)
    40 continue
    DELAY = ((-(ALOG(1.0-DRAW)))**(1.0/CC))*BB
    DELAY = (DELAY+3.0) *(-1.0)
    go to 50
    20 continue

    !     SUBSEQUENT REGENERATION

    BB = BSUB(IT,ISPE)
    CC = CSUB(IT,ISPE)
    if (IB.ne.2) go to 30
    if (ISPE.ne.3.and. ISPE.ne.8.and. ISPE.ne.9)&
         &go to 30
    if (ISPE.eq.3) I = 1
    if (ISPE.eq.8) I = 3
    if (ISPE.eq.9) I = 4
    BB = BBW(IT,I)
    CC = CBW(IT,I)
    30 continue
    DELAY = ((-(ALOG(1.0-DRAW)))**(1.0/CC))*BB
    DELAY = DELAY-4.0
    50 continue

    if (DELAY .ge.10.) then
       DELAY = 10.
    else if (DELAY .le.0.) then
       DELAY = 0.
    end if

    return
  end subroutine ESDLAY_EM

end module ESDLAY_EM_MOD
