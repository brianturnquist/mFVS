!===========================================!
!   Predict advance species probabilities   !
!===========================================!
! EM $Id$
! EM implementation of ESPADV (SP09 + MOD14), renamed ESPADV_EM. The EM
! BINDIMPL routine binds it to the dispatcher in dispatch/espadv_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module ESPADV_EM_MOD
  implicit none
  private
  public :: ESPADV_EM

contains

  subroutine ESPADV_EM
    use ESCOMN_MOD, only: IHAB, IPREP, NNID, BAA, BAALN, BAASQ, BWAF, BWB4, ELEVSQ, REGT, SLO, &
         &TIME, XCOS, XSIN, OCURHT, OCURNF
    use ESCOM2_MOD, only: CHAB, CPRE, PADV
    use ESHAP_MOD, only: IFO, XESMLT
    use PDEN_MOD, only: OVER
    use PLOT_MOD, only: ELEV
    implicit none

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    real    :: PN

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

    !     PROB OF ADVANCED WHITEBARK PINE (USE NI WP)

    if (IPREP.gt.3) go to 20
    PN = -1.8733029 +CHAB(IHAB,1) -1.5893204*XCOS -3.7865858*XSIN&
         &-3.9780395*SLO -0.228477*TIME +.0251953*BAA -.0003143*BAASQ&
         &+0.0385460*ELEV +CPRE(IPREP,1)
    if (OVER(1,NNID).gt.9.95) PN = PN +0.6721733
    if (IFO.eq.7.or.IFO.eq.16) PN = PN -1.1379313
    PADV(1) = (1.0/(1.0+EXP(-PN)))*OCURHT(IHAB,1)*XESMLT(1)&
         &*OCURNF(IFO,1)

    !     PROB OF ADVANCED WESTERN LARCH (USE NI WL)

    20 continue
    if (IPREP.gt.2) go to 21
    PN = -5.0092864 +0.2560369*XCOS +1.5965058*XSIN +CHAB(IHAB,2)&
         &-0.1719499*SLO
    if (OVER(2,NNID).gt.9.95) PN = PN +2.1039474
    PADV(2) = (1.0/(1.0+EXP(-PN))) * OCURHT(IHAB,2)  *XESMLT(2)&
         &*OCURNF(IFO,2)

    !     PROB OF ADVANCED DOUGLAS-FIR (USE NI DF)

    21 continue
    PN = -.691118 +CHAB(IHAB,3)+CPRE(IPREP,3)-.224932*XCOS-.461642*&
         &XSIN +1.390878*SLO+.0151871*BAA -.0000814*BAASQ -.0137814*ELEV
    if (OVER(3,NNID).gt.9.95) PN = PN +1.0047915
    PADV(3) = (1.0/(1.0+EXP(-PN))) * OCURHT(IHAB,3)   *XESMLT(3)&
         &*OCURNF(IFO,3)

    !     PROB OF ADVANCED LIMBER PINE (USE IE LM)

    PADV(4) = 0.

    !     PROB OF ADVANCED SUBALPINE LARCH (USE IE AF)

    if (IPREP.gt.3) go to 22
    PN = -14.9235325+CHAB(IHAB,5) +.2327975*XCOS -.8445729*XSIN&
         &+.0810013*SLO +CPRE(IPREP,5) +.0053038*BAA +.4097059*ELEV&
         &-.0603046*REGT -.0542131*BWAF -.0033011*ELEVSQ
    if (OVER(5,NNID).gt.9.95) PN = PN +1.6659029
    PADV(5) = (1.0/(1.0+EXP(-PN))) * OCURHT(IHAB,5)  *XESMLT(5)&
         &*OCURNF(IFO,5)

    !     PROB OF ADVANCED ROCKY MTN JUNIPER (USE IE JU)

    22 continue
    PADV(6) = 0.

    !     PROB OF ADVANCED LODGEPOLE PINE (USE NI LP)

    if (IPREP.gt.3) go to 28
    PN = -7.8876414 +CHAB(IHAB,7) -1.7125410*SLO +0.2981326*BAALN&
         &+0.0457937*ELEV
    if (OVER(7,NNID).gt.9.95) PN = PN+ 2.4799900
    PADV(7) = (1.0/(1.0+EXP(-PN))) * OCURHT(IHAB,7)  *XESMLT(7)&
         &*OCURNF(IFO,7)

    !     PROB OF ADVANCED ENGELMANN SPRUCE (USE NI ES)

    28 continue
    PN = -12.2236052 +0.2787733*ELEV -.0019948*ELEVSQ&
         &-.0924103*REGT +.1547716*BWB4 -.0478975*BWAF +CPRE(IPREP,8)
    if (OVER(8,NNID).gt.9.95) PN = PN +1.4522984
    if (IFO.eq.19.or.IFO.eq.20) PN = PN +1.1484108
    if (IFO.eq.14.or.IFO.eq.16) PN = PN +0.9481026
    if (IFO.eq.4) PN = PN +0.8911886
    if (IFO.eq.5) PN = PN +0.9723801
    PADV(8) = (1.0/(1.0+EXP(-PN))) * OCURHT(IHAB,8)  *XESMLT(8)&
         &*OCURNF(IFO,8)

    !     PROB OF ADVANCED SUBALPINE FIR (USE NI AF)

    if (IPREP.gt.3) go to 32
    PN = -14.9235325+CHAB(IHAB,9) +.2327975*XCOS -.8445729*XSIN&
         &+.0810013*SLO +CPRE(IPREP,9) +.0053038*BAA +.4097059*ELEV&
         &-.0603046*REGT -.0542131*BWAF -.0033011*ELEVSQ
    if (OVER(9,NNID).gt.9.95) PN = PN +1.6659029
    PADV(9) = (1.0/(1.0+EXP(-PN))) * OCURHT(IHAB,9)  *XESMLT(9)&
         &*OCURNF(IFO,9)

    !     PROB OF ADVANCED PONDEROSA PINE (USE NI PP)

    32 continue
    if (IPREP.gt.3) go to 34
    PN = -2.0755525 -2.5323539*XCOS -0.5925702*XSIN -0.5511553*SLO&
         &+.0227489*BAA -.0002398*BAASQ -.1262596*REGT -.0857334*BWAF&
         &+CHAB(IHAB,10) +CPRE(IPREP,10)
    if (IFO.eq.19.or.IFO.eq.20) PN = PN +1.5321411
    if (OVER(10,NNID).gt.9.95) PN = PN +1.0523320
    PADV(10) = (1.0/(1.0+EXP(-PN))) * OCURHT(IHAB,10)*XESMLT(10)&
         &*OCURNF(IFO,10)

    !     PROB OF ADVANCED FOR ANY OTHER SPECIES

    34 continue
    PADV(11) = 0.0
    PADV(12) = 0.0
    PADV(13) = 0.0
    PADV(14) = 0.0
    PADV(15) = 0.0
    PADV(16) = 0.0
    PADV(17) = 0.0
    PADV(18) = 0.0
    PADV(19) = 0.0

    return
  end subroutine ESPADV_EM

end module ESPADV_EM_MOD
