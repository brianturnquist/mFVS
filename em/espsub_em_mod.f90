!==============================================!
!   Predict subsequent species probabilities   !
!==============================================!
! EM $Id$
! EM implementation of ESPSUB (SP09 + MOD14), renamed ESPSUB_EM. The EM
! BINDIMPL routine binds it to the dispatcher in dispatch/espsub_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module ESPSUB_EM_MOD
  implicit none
  private
  public :: ESPSUB_EM

contains

  subroutine ESPSUB_EM
    use ESCOMN_MOD, only: IHAB, IPHY, IPREP, NNID, BAA, BAALN, ELEVSQ, SLO, SQBWAF, SQREGT, &
         &TIME, XCOS, XSIN, OCURHT, OCURNF
    use ESCOM2_MOD, only: DHAB, DPRE, PSUB
    use ESHAP_MOD, only: IFO, XESMLT
    use PDEN_MOD, only: OVER
    use PLOT_MOD, only: ELEV
    implicit none

    !     PREDICT THE PROBABILITY OF SUBSEQUENT SPECIES.
    !     PLANTING COEFFICIENTS NOT INCLUDED IN THIS SUBROUTINE.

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

    !     PROB OF SUBSEQUENT WHITEBARK PINE (USE NI WP)

    PN = -2.4158523 +DHAB(IHAB,1) -.0190109*XCOS -1.3862606*XSIN&
         &-1.8366897*SLO +DPRE(IPREP,1) -.0096275*BAA&
         &-0.0480603*ELEV +.5816639*SQRT(TIME)
    if (IFO.eq.7.or.IFO.eq.10.or.IFO.eq.16) PN = PN-1.5468744
    if (OVER(1,NNID).gt.9.95) PN = PN +1.1525173
    PSUB(1) = (1.0/(1.0+EXP(-PN))) * OCURHT(IHAB,1)  *XESMLT(1)&
         &*OCURNF(IFO,1)

    !     PROB OF SUBSEQUENT WESTERN LARCH (USE NI WL)

    PN = -6.6374979 +DHAB(IHAB,2) +1.4214396*XCOS +0.7795442*XSIN&
         &-.4926099*SLO +DPRE(IPREP,2) -0.0097349*BAA +0.1260484*ELEV&
         &-0.0016995*ELEVSQ
    if (OVER(2,NNID).gt.9.95) PN = PN +1.1026379
    if (IFO.eq.9.or.IFO.eq.10.or.IFO.eq.14.or.IFO.eq.16)&
         &PN = PN+1.8727359
    PSUB(2) = (1.0/(1.0+EXP(-PN))) * OCURHT(IHAB,2)  *XESMLT(2)&
         &*OCURNF(IFO,2)

    !     PROB OF SUBSEQUENT DOUGLAS-FIR (USE NI DF)

    PN = -2.6235752 +DHAB(IHAB,3) +DPRE(IPREP,3) +0.5771993*XCOS&
         &-.0248810*XSIN +0.2794252*SLO -.0058675*BAA -0.0229114*ELEV&
         &+0.6120327*SQREGT      +0.5549276*SQBWAF
    if (OVER(3,NNID).gt.9.95) PN = PN+0.2350508
    if (IFO.eq.19.or.IFO.eq.20) PN = PN-0.6635007
    if (IFO.eq.7.or.IFO.eq.9.or.IFO.eq.10.or.IFO.eq.11.or.IFO.&
         &EQ.12.or.IFO.eq.3) PN = PN+0.6195183
    PSUB(3) = (1.0/(1.0+EXP(-PN))) * OCURHT(IHAB,3)  *XESMLT(3)&
         &*OCURNF(IFO,3)

    !     PROB OF SUBSEQUENT LIMBER PINE (USE IE LM)

    PSUB(4) = 0.

    !     PROB OF SUBSEQUENT SUBALPINE LARCH (USE IE AF)

    PN = -7.7326031 +DHAB(IHAB,5) +0.8712742*XCOS&
         &+.4329470*XSIN -1.7512965*SLO -.0112333*BAA +.0526394*ELEV&
         &+0.5499482*SQREGT +0.4826650*SQBWAF +DPRE(IPREP,5)
    if (IFO.eq.14.or.IFO.eq.16) PN = PN +0.8137509
    if (OVER(5,NNID).gt.9.95) PN = PN +0.5798956
    PSUB(5) = (1.0/(1.0+EXP(-PN))) * OCURHT(IHAB,5)  *XESMLT(5)&
         &*OCURNF(IFO,5)

    !     PROB OF SUBSEQUENT ROCKY MTN JUNIPER (USE IE JU)

    PSUB(6) = 0.

    !     PROB OF SUBSEQUENT LODGEPOLE PINE (USE NI LP)

    PN = -0.9637001+DHAB(IHAB,7)  -3.1974275*SLO -0.6840911*XCOS&
         &-0.1853668*XSIN -0.0317628*BAA +DPRE(IPREP,7)
    if (OVER(7,NNID).gt.9.95) PN = PN +1.5827047
    if (IFO.eq.4.or.IFO.eq.5.or.IFO.eq.17.or.IFO.eq.19)&
         &PN = PN -1.4140185
    if (IPHY.eq.1) PN = PN +0.7254971
    PSUB(7) = (1.0/(1.0+EXP(-PN))) * OCURHT(IHAB,7)  *XESMLT(7)&
         &*OCURNF(IFO,7)

    !     PROB OF SUBSEQUENT ENGELMANN SPRUCE (USE NI ES)

    PN = -17.6667213 +DHAB(IHAB,8) +1.5222952*XCOS +1.0029485*XSIN&
         &-2.0576222*SLO -.2404502*BAALN +3.173367*ALOG(ELEV)&
         &+DPRE(IPREP,8)    +0.5579416*SQREGT +0.7190073*SQBWAF
    if (OVER(8,NNID).gt.9.95) PN = PN +1.3091471
    if (IFO.eq.3.or.IFO.eq.11.or.IFO.eq.12) PN = PN -0.5256087
    if (IFO.eq.4) PN = PN +1.1098698
    if (IFO.eq.9.or.IFO.eq.10) PN = PN +0.3115149
    if (IFO.eq.14) PN = PN +2.3169837
    if (IFO.eq.19) PN = PN -0.3958037
    if (IFO.eq.5) PN = PN +.9730915
    if (IFO.eq.17) PN = PN +0.9142514
    if (IFO.eq.20) PN = PN +0.7438718
    PSUB(8) = (1.0/(1.0+EXP(-PN))) * OCURHT(IHAB,8)  *XESMLT(8)&
         &*OCURNF(IFO,8)

    !     PROB OF SUBSEQUENT SUBALPINE FIR (USE NI AF)

    PN = -7.7326031 +DHAB(IHAB,9) +0.8712742*XCOS&
         &+.4329470*XSIN -1.7512965*SLO -.0112333*BAA +.0526394*ELEV&
         &+0.5499482*SQREGT +0.4826650*SQBWAF +DPRE(IPREP,9)
    if (IFO.eq.14.or.IFO.eq.16) PN = PN +0.8137509
    if (OVER(9,NNID).gt.9.95) PN = PN +0.5798956
    PSUB(9) = (1.0/(1.0+EXP(-PN))) * OCURHT(IHAB,9)  *XESMLT(9)&
         &*OCURNF(IFO,9)

    !     PROB OF SUBSEQUENT PONDEROSA PINE (USE NI PP)

    PN = -3.9285939 -0.7116187*XCOS -0.2141754*XSIN&
         &+DHAB(IHAB,10) +DPRE(IPREP,10) -.6540064*SLO -.3319028*BAALN&
         &-0.0370099*ELEV +0.4603494*SQRT(TIME)
    if (OVER(10,NNID).gt.9.95) PN = PN +1.0770060
    if (IFO.eq.16.or.IFO.eq.17) PN = PN +1.8764150
    if (IFO.eq.3.or.IFO.eq.19.or.IFO.eq.20.or.IFO.eq.14)&
         &PN = PN+2.4815869
    if (IPHY.eq.4.or.IPHY.eq.5) PN = PN +0.346372
    PSUB(10) = (1.0/(1.0+EXP(-PN))) * OCURHT(IHAB,10)*XESMLT(10)&
         &*OCURNF(IFO,10)

    !     PROB OF SUBSEQUENT ANY OTHER SPECIES

    PSUB(11) = 0.0
    PSUB(12) = 0.0
    PSUB(13) = 0.0
    PSUB(14) = 0.0
    PSUB(15) = 0.0
    PSUB(16) = 0.0
    PSUB(17) = 0.0
    PSUB(18) = 0.0
    PSUB(19) = 0.0

    return
  end subroutine ESPSUB_EM

end module ESPSUB_EM_MOD
