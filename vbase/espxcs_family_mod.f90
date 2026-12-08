!==========================================!
!   Predict excess species probabilities   !
!==========================================!
! CI, EM, IE and KT share the equations. EM uses the subalpine fir
! equation for subalpine larch (slot 5) and sets slots 4 and 6 to zero.
module ESPXCS_SHARED_MOD
  implicit none
  private
  public :: ESPXCS_SHARED

contains

  subroutine ESPXCS_SHARED
    use VARCFG_MOD, only: CFG_MAXSP, CFG_VARIANTCD
    use ESCOMN_MOD, only: IHAB, IPHY, IPREP, NNID, BAA, BAALN, BWAF, BWB4, ELEVSQ, REGT, SLO, &
         &TIME, XCOS, XSIN, OCURHT, OCURNF
    use ESCOM2_MOD, only: FHAB, FPRE, PXCS
    use ESHAP_MOD, only: IFO, XESMLT
    use PDEN_MOD, only: OVER
    use PLOT_MOD, only: ELEV
    implicit none

    ! Variables
    real    :: PN
    integer :: ISPC, FIRST_AF

    !     PREDICT THE PROBABILITY OF EXCESS SPECIES
    !     P(EXCESS WWP)  3/24/87

    PN = -2.6601112 -0.2103586*XCOS -2.1766529*XSIN -2.6159747*SLO&
         &-.0170345*BAA +0.3166977*BAALN +FHAB(IHAB,1)
    if (OVER(1,NNID).gt.9.95) PN = PN +1.0546575
    if (IFO.eq.7.or.IFO.eq.10.or.IFO.eq.16) PN = PN -1.8648362
    if (IFO.eq.5) PN = PN -0.5629999
    PXCS(1) = (1./(1.+EXP(-PN)))*XESMLT(1)*OCURHT(IHAB,1)*OCURNF(IFO,1)

    !     P(EXCESS LARCH). 3/22/87

    PN = -15.2532959 +1.5877491*XCOS +0.4421725*XSIN -1.5027288*SLO&
         &+.4384918*ELEV -.0051305*ELEVSQ +FPRE(IPREP,2) +FHAB(IHAB,2)
    if (IFO.eq.9.or.IFO.eq.10.or.IFO.eq.14.or.IFO.eq.16) PN = PN&
         &+2.3989265
    if (OVER(2,NNID).gt.9.95) PN = PN +1.2872436
    PXCS(2) = (1./(1.+EXP(-PN)))*XESMLT(2)*OCURHT(IHAB,2)*OCURNF(IFO,2)

    !     P(EXCESS DOUGLAS-FIR).

    PN = -2.0080204 -.1351578*XCOS -.3944477*XSIN +.8531865*SLO&
         &-.0383463*ELEV +.0652054*TIME +FHAB(IHAB,3) +FPRE(IPREP,3)
    if (IFO.eq.3.or.IFO.eq.9.or.IFO.eq.12.or.IFO.eq.16) PN = PN&
         &+1.3155589
    if (OVER(3,NNID).gt.9.95) PN = PN +.7341939
    PXCS(3) = (1./(1.+EXP(-PN)))*XESMLT(3)*OCURHT(IHAB,3)*OCURNF(IFO,3)

    if (CFG_VARIANTCD.eq.'EM') then
       PXCS(4) = 0.0
       PXCS(6) = 0.0
       FIRST_AF = 5
    else
       FIRST_AF = 9
       !     P(EXCESS GRAND FIR).

       PN = -6.1448393 +FHAB(IHAB,4) +1.4774529*XCOS +.2616096*XSIN&
            &-.4769181*SLO +FPRE(IPREP,4) -.0048863*BAA +.2789069*ELEV&
            &-.0036567*ELEVSQ +.0582383*REGT +.0502622*BWAF&
            &+.1356740*BAALN
       if (OVER(4,NNID).gt.9.95) PN = PN+.4348936
       if (IFO.eq.14.or.IFO.eq.16) PN = PN -0.5188152
       if (IFO.eq.19.or.IFO.eq.20) PN = PN -0.7681130
       PXCS(4) = (1./(1.+EXP(-PN)))*XESMLT(4)*OCURHT(IHAB,4)*OCURNF(IFO,4)

       !     P(EXCESS W. HEMLOCK) 3/20/87

       PN = -9.3195372 +4.3167849*XCOS -.9011113*XSIN -.1339375*SLO&
            &+.3964820*ELEV -.0055853*ELEVSQ +.0896454*TIME +FPRE(IPREP,7)
       if (OVER(5,NNID).gt.9.95) PN = PN +1.0252551
       PXCS(5) = (1./(1.+EXP(-PN)))*XESMLT(5)*OCURHT(IHAB,5)*OCURNF(IFO,5)

       !     P(EXCESS WESTERN REDCEDAR). 3/26/87

       PN = -1.2917893 +1.9611115*XCOS -.0809641*XSIN  -.6731737*SLO&
            &+ .0717763*TIME +FPRE(IPREP,6) +FHAB(IHAB,6)
       if (OVER(6,NNID).gt.9.95) PN = PN +1.3999580
       PXCS(6) = (1./(1.+EXP(-PN)))*XESMLT(6)*OCURHT(IHAB,6)*OCURNF(IFO,6)
    end if

    !     P(EXCESS LODGEPOLE PINE).

    PN = -2.6488557 +FHAB(IHAB,7) +0.9309435*XCOS -0.2925614*XSIN&
         &-2.4103925*SLO -.3734260*BAALN +.0142129*ELEV +FPRE(IPREP,7)
    if (OVER(7,NNID).gt.9.95) PN = PN +2.5861046
    if (IPHY.eq.1) PN = PN +1.1320554
    PXCS(7) = (1./(1.+EXP(-PN)))*XESMLT(7)*OCURHT(IHAB,7)*OCURNF(IFO,7)

    !     P(EXCESS ENGELMANN SPRUCE). 04/08/87

    PN = -26.3272057 +0.7454571*ELEV -0.0064948*ELEVSQ -1.9590315*SLO&
         &+0.0703796*TIME +FHAB(IHAB,8) +FPRE(IPREP,8)
    if (OVER(8,NNID).gt.9.95) PN = PN +1.2224044
    PXCS(8) = (1./(1.+EXP(-PN)))*XESMLT(8)*OCURHT(IHAB,8)*OCURNF(IFO,8)

    !     P(EXCESS SUBALPINE FIR).

    do ISPC = FIRST_AF,9,4
       PN = -7.4072008 +FHAB(IHAB,ISPC) +1.0363630*XCOS +0.2825538*XSIN&
            &-1.5201763*SLO +0.0569783*ELEV -0.1950940*BWB4&
            &+FPRE(IPREP,ISPC)
       if (IFO.eq.3.or.IFO.eq.9.or.IFO.eq.10.or.IFO.eq.11.or.IFO.eq.12.&
            &OR.IFO.eq.14.or.IFO.eq.16) PN = PN +1.2027771
       if (OVER(ISPC,NNID).gt.9.95) PN = PN +1.5097677
       PXCS(ISPC) = (1./(1.+EXP(-PN)))*XESMLT(ISPC)*OCURHT(IHAB,ISPC)*OCURNF(IFO,ISPC)
    end do

    !     P(EXCESS PONDEROSA PINE) 3/26/87

    PN = -18.8911858 +.6606922*ELEV -.0068996*ELEVSQ +FHAB(IHAB,10)
    if (OVER(10,NNID).gt.9.95) PN = PN +.9117771
    PXCS(10) = (1.0/(1.0+EXP(-PN)))*XESMLT(10)*OCURHT(IHAB,10)&
         &*OCURNF(IFO,10)

    ! Clear the remaining species up to the active variant limit.

    PXCS(11:CFG_MAXSP) = 0.0
    return
  end subroutine ESPXCS_SHARED

end module ESPXCS_SHARED_MOD
