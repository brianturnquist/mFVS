!===========================================!
!   Probabilities of advance regeneration   !
!===========================================!
! IE and KT share the equations of the full establishment model. EM
! uses proxies for its limber pine, subalpine larch and Rocky Mountain
! juniper. Species above the tenth have no advance regeneration; each
! variant clears its own native species.
!
! Upstream provenance (USDAForestService/ForestVegetationSimulator).
! Last reconciled upstream commit: c2105365 (MRG01).
!   ESPADV_EM  em/espadv.f    EM
!   ESPADV_IE  ie/espadv.f    IE
!   ESPADV_KT  estb/espadv.f  KT
module ESPADV_SHARED_MOD
  implicit none
  private
  public :: ESPADV_SHARED

contains

  subroutine ESPADV_SHARED
    use VARCFG_MOD, only: CFG_VARIANTCD
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none

    select case (CFG_VARIANTCD)
    case ('EM')
      call PREDICT_ADVANCE(.true.,.true.,.false.)
    case ('IE')
      call PREDICT_ADVANCE(.false.,.true.,.true.)
    case ('KT')
      call PREDICT_ADVANCE(.false.,.false.,.false.)
    case default
      call DISPATCH_UNBOUND('ESPADV_SHARED')
    end select

  contains

    subroutine PREDICT_ADVANCE(EM_PROXIES,CLEAR_12_TO_19,CLEAR_20_TO_23)
      use ESCOMN_MOD, only: IHAB, IPHY, IPREP, NNID, BAA, BAALN, BAASQ, BWAF, BWB4, ELEVSQ, REGT, &
           &SLO, TIME, XCOS, XSIN, OCURHT, OCURNF
      use ESCOM2_MOD, only: CHAB, CPRE, PADV
      use ESHAP_MOD, only: IFO, XESMLT
      use PDEN_MOD, only: OVER
      use PLOT_MOD, only: ELEV
      implicit none

      ! Common blocks
      include 'PRGPRM.f90'

      ! EM species:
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

      ! Variables
      logical, intent(in) :: EM_PROXIES,CLEAR_12_TO_19,CLEAR_20_TO_23
      real    :: PN

      !     PREDICT PROBS OF ADVANCE SPECIES. P(ADVANCE WHITE PINE)

      if (IPREP.gt.3) go to 20
      PN = -1.8733029 +CHAB(IHAB,1) -1.5893204*XCOS -3.7865858*XSIN&
           &-3.9780395*SLO -0.228477*TIME +.0251953*BAA -.0003143*BAASQ&
           &+0.0385460*ELEV +CPRE(IPREP,1)
      if (OVER(1,NNID).gt.9.95) PN = PN +0.6721733
      if (IFO.eq.7.or.IFO.eq.16) PN = PN -1.1379313
      PADV(1) = (1.0/(1.0+EXP(-PN)))*OCURHT(IHAB,1)*XESMLT(1)&
           &*OCURNF(IFO,1)

      !     P(ADVANCE WESTERN LARCH).

      20 continue
      if (IPREP.gt.2) go to 21
      PN = -5.0092864 +0.2560369*XCOS +1.5965058*XSIN +CHAB(IHAB,2)&
           &-0.1719499*SLO
      if (OVER(2,NNID).gt.9.95) PN = PN +2.1039474
      PADV(2) = (1.0/(1.0+EXP(-PN))) * OCURHT(IHAB,2)  *XESMLT(2)&
           &*OCURNF(IFO,2)

      !     P(ADVANCE DOUGLAS-FIR). 3/22/87

      21 continue
      PN = -.691118 +CHAB(IHAB,3)+CPRE(IPREP,3)-.224932*XCOS-.461642*&
           &XSIN +1.390878*SLO+.0151871*BAA -.0000814*BAASQ -.0137814*ELEV
      if (OVER(3,NNID).gt.9.95) PN = PN +1.0047915
      PADV(3) = (1.0/(1.0+EXP(-PN))) * OCURHT(IHAB,3)   *XESMLT(3)&
           &*OCURNF(IFO,3)

      if (EM_PROXIES) then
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
      else
         !     P(ADVANCE GRAND FIR).

         PN = -2.8426666  +CHAB(IHAB,4) +CPRE(IPREP,4)&
              &+1.3658730*SLO+ .0072484*BAA -.0000307*BAASQ +.1643756*ELEV&
              &-0.0020789*ELEVSQ -0.1182024*REGT -0.1092534*BWAF
         if (OVER(4,NNID).gt.9.95) PN = PN +1.0538200
         PADV(4) = (1.0/(1.0+EXP(-PN))) * OCURHT(IHAB,4) *XESMLT(4)&
              &*OCURNF(IFO,4)

         !     P(ADVANCE WESTERN HEMLOCK)

         PN = -1.8378316 +3.8978596*XCOS -0.4192431*XSIN -0.0317794*SLO&
              &+CPRE(IPREP,5)
         if (OVER(5,NNID).gt.9.95) PN = PN +1.1918564
         PADV(5) = (1.0/(1.0+EXP(-PN))) * OCURHT(IHAB,5)   *XESMLT(5)&
              &*OCURNF(IFO,5)

         !     P(ADVANCE WESTERN REDCEDAR) 3/19/87

         PN = -0.3039302 +0.6771111*XCOS -1.0103344*XSIN +1.7631934*SLO&
              &+.0057510*BAA -.0390010*ELEV -.0818480*TIME  +CPRE(IPREP,6)
         if (IFO.eq.4) PN = PN -1.1554776
         if (OVER(6,NNID).gt.9.95) PN = PN +1.4044088
         if (IPHY.eq.1) PN = PN +1.1103909
         PADV(6) = (1.0/(1.0+EXP(-PN))) * OCURHT(IHAB,6)  *XESMLT(6)&
              &*OCURNF(IFO,6)
      end if

      !     P(ADVANCE LODGEPOLE PINE). 3/25/87

      if (IPREP.gt.3) go to 28
      PN = -7.8876414 +CHAB(IHAB,7) -1.7125410*SLO +0.2981326*BAALN&
           &+0.0457937*ELEV
      if (OVER(7,NNID).gt.9.95) PN = PN+ 2.4799900
      PADV(7) = (1.0/(1.0+EXP(-PN))) * OCURHT(IHAB,7)  *XESMLT(7)&
           &*OCURNF(IFO,7)

      !     P(ADVANCE ENGELMANN SPRUCE)   10/03/89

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

      !     P(ADVANCE SUBALPINE FIR)   9/13/89

      if (IPREP.gt.3) go to 32
      PN = -14.9235325+CHAB(IHAB,9) +.2327975*XCOS -.8445729*XSIN&
           &+.0810013*SLO +CPRE(IPREP,9) +.0053038*BAA +.4097059*ELEV&
           &-.0603046*REGT -.0542131*BWAF -.0033011*ELEVSQ
      if (OVER(9,NNID).gt.9.95) PN = PN +1.6659029
      PADV(9) = (1.0/(1.0+EXP(-PN))) * OCURHT(IHAB,9)  *XESMLT(9)&
           &*OCURNF(IFO,9)

      !     P(ADVANCE PONDEROSA PINE) 3/24/87

      32 continue
      if (IPREP.gt.3) go to 34
      PN = -2.0755525 -2.5323539*XCOS -0.5925702*XSIN -0.5511553*SLO&
           &+.0227489*BAA -.0002398*BAASQ -.1262596*REGT -.0857334*BWAF&
           &+CHAB(IHAB,10) +CPRE(IPREP,10)
      if (IFO.eq.19.or.IFO.eq.20) PN = PN +1.5321411
      if (OVER(10,NNID).gt.9.95) PN = PN +1.0523320
      PADV(10) = (1.0/(1.0+EXP(-PN))) * OCURHT(IHAB,10)*XESMLT(10)&
           &*OCURNF(IFO,10)

      !     P(ADVANCE OTHER SPECIES)
      34 continue
      PADV(11) = 0.0
      if (CLEAR_12_TO_19) then
         PADV(12) = 0.0
         PADV(13) = 0.0
         PADV(14) = 0.0
         PADV(15) = 0.0
         PADV(16) = 0.0
         PADV(17) = 0.0
         PADV(18) = 0.0
         PADV(19) = 0.0
      end if
      if (CLEAR_20_TO_23) then
         PADV(20) = 0.0
         PADV(21) = 0.0
         PADV(22) = 0.0
         PADV(23) = 0.0
      end if

      return
    end subroutine PREDICT_ADVANCE

  end subroutine ESPADV_SHARED

end module ESPADV_SHARED_MOD
