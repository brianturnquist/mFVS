!===============================================!
!   Write the FVSSTAND post-processor's input   !
!===============================================!
! BC and ON write metric units. CS, LS, NE and SN report merchantable and sawlog
! volume where the other U.S. variants report total and merchantable volume.
!
! Upstream provenance (USDAForestService/ForestVegetationSimulator).
! Last reconciled upstream commit: 5d725206 (MRG03t).
!   FVSSTD_METRIC  metric/vbase/fvsstd.f  BC, ON
!   FVSSTD_VBASE  vbase/fvsstd.f  AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS
module FVSSTD_FAMILY_MOD
  implicit none
  private
  public :: FVSSTD_FAMILY

contains

  subroutine FVSSTD_FAMILY (IWHO)
    use GRDTIM_MOD, only: GRDTIM
    use ISTLNB_MOD, only: ISTLNB
    use MYOPEN_MOD, only: MYOPEN
    use REVISE_MOD, only: REVISE
    use VARCFG_MOD, only: CFG_LMETRICVAR, CFG_MAXSP, CFG_MAXTRE
    use BRATIO_MOD, only: BRATIO
    use EXMIST_MOD, only: MISGET
    use RCDSET_MOD, only: RCDSET
    use OPFIND_MOD, only: OPFIND, OPGET, OPDONE
    use SDICAL_MOD, only: SDICLS
    use FVSSTD_STATE_MOD, only: FSTOPEN, KOLIST
    use HTCAL_MOD, only: IHTG
    use METRIC_MOD, only: FTTOM, ACRTOHA, FT2PACRTOM2PHA
    use STDSTK_MOD, only: NBFDEF, NCFDEF, PDBH, PHT, PMRBFV, PMRCFV, PTOCFV, PSCFV
    use VARCOM_MOD, only: PTBALT
    use WORKCM_MOD, only: WORK1
    use ARRAYS_MOD, only: CRWDTH, DBH, DEFECT, DG, HT, HTG, ICR, IDTREE, IND1, ISP, PROB, &
         &WK2, WK3
    use PLOT_MOD, only: MGMID, NPLT, FIAJSP, IAGE, IFINT, IPTINV, ISISP, KODFOR, BA, &
         &FINT, GROSPC, SAMWT, SITEAR
    use CONTRL_MOD, only: VARACD, KWDFIL, LSTART, ICYC, IDG, IREC2, ITRN, JOSTND, ISCT, IY, &
         &FINTM
    implicit none

    !     CREATE A FILE FOR FVSTAND POST-PROCESSOR INPUT.

    !     IWHO=1 IF CALLED FROM MAIN, IWHO=2 IF CALLED FROM CUTS

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: IWHO,MYACT(1),KSDI,IOPEN,I,NTODO,ITODO,NPRMS,IACTK,IDT
    integer :: KODE,JYR,IP,ITPLAB,ITMFOR,IBA,IKNT,ISITE
    integer :: KAGE,ISPC,I1,I2,I3,IICR,IDMR,ICDF,IBDF,IPTBAL
    real    :: TEM(6),TEMSDI,STAGEA,STAGEB,XXWT,TEMBA,P,DP,CW,DGI
    real    :: PDBHI,PHTI,DUMSDI
    real    :: AREA_UNIT,BA_UNIT,HEIGHT_UNIT   ! metric conversions; 1 in the U.S.
    dimension CLAB1(2)
    character(len=11) :: CISN
    character(len=8) :: TIM
    character(len=10) :: DAT
    character(len=8) :: TID
    character(len=4) :: CLAB1
    character(len=10) :: REV
    integer*4 :: IDCMP1,IDCMP2
    data MYACT/204/
    data IDCMP1,IDCMP2/10000000,20000000/
    data CLAB1/'TREE','CUT '/

    AREA_UNIT = 1.0
    BA_UNIT = 1.0
    HEIGHT_UNIT = 1.0
    if (CFG_LMETRICVAR) then
       AREA_UNIT = ACRtoHA
       BA_UNIT = FT2pACRtoM2pHA
       HEIGHT_UNIT = FTtoM
    end if

    do I = 1,6
       TEM(I) = 0.0
    end do

    !  COMPUTE CURRENT SDI FOR PRINTING

    TEMSDI = 0.
    call SDICLS(0,0.,999.,1,TEMSDI,DUMSDI,STAGEA,STAGEB,0)
    KSDI = INT((TEMSDI/AREA_UNIT)/GROSPC + 0.5)

    !  SET OLD VOLUME VARIABLES TO ZERO IF THIS IS CYCLE 0

    if (LSTART) then
       IOPEN = 0
       do I = 1,ITRN
          PTOCFV(I) = 0.
          PMRCFV(I) = 0.
          PSCFV(I) = 0.
          PMRBFV(I) = 0.
          NCFDEF(I) = 0
          NBFDEF(I) = 0
          10 continue
       end do
    end if

    !  SET OLD PPE VARIABLE TO BLANK, BUT KEEP TO PRESERVE HEADER FORMAT

    CISN = '           '

    !  FIND OUT IF THERE IS A FVSSTAND OPTION.

    call OPFIND (1,MYACT(1),NTODO)

    !  IF THERE ARE NONE TO DO, RETURN

    if (NTODO.eq.0) go to 220

    !  ELSE: DO THE OPTIONS PRESENT.

    do ITODO = 1,NTODO
       call OPGET (ITODO,2,IDT,IACTK,NPRMS,TEM)
       if (IACTK.lt.0) goto 200

       !  IF THE OUTPUT FILE IS NOT OPEN, OPEN IT.

       if (.not.FSTOPEN) then
          call MYOPEN(KOLIST,KWDFIL(1:ISTLNB(KWDFIL))//'.fst',&
               &5,170,0,1,1,0,KODE)
          if (KODE .gt.0) then
             write(JOSTND,*)'FVSSTAND FILE DID NOT OPEN'
             call RCDSET (2,.true.)
             go to 200
          end if
          FSTOPEN = .true.
       end if

       !  LET IP BE THE RECORD OUTPUT COUNT
       !  SET THE OUTPUT REPORTING YEAR.

       if (IWHO .eq.1) then
          JYR = IY(ICYC+1)
          IP = ITRN
          ITPLAB = 1
       else
          JYR = IY(ICYC)
          IP = 0
          do I = 1,ITRN
             if (WK3(I) .gt.0.) IP = IP+1
             1 continue
          end do
          ITPLAB = 2
       end if

       !  IF AT THE PRE-PROJECTION TIME, FIND OUT IF A FVSSTAND HAS BEEN
       !  SUPPRESSED. IF YES, BRANCH TO NOT ACCOMPLISH THE REQUEST.
       !  ONLY MARK THE OPTION DONE IF THIS IS CALLED FROM MAIN.

       if (LSTART) then
          if (NPRMS.ge.1.and. TEM(1).eq.1.) goto 200
          if (NPRMS.ge.1.and. TEM(1).eq.2)call OPDONE(ITODO,JYR)
       else
          if (NPRMS.ge.1.and. TEM(1).eq.2.) goto 200
          if (IWHO .eq.1) then
             call OPDONE (ITODO,JYR-1)
          else
          end if
       end if

       !  WRITE A MARKER AND THE NUMBER OF RECORDS WHICH FOLLOW.

       XXWT = SAMWT
       call REVISE (VARACD,REV)
       call GRDTIM (DAT,TIM)
       select case (VARACD)
       case ('KT')
          ITMFOR = KODFOR/100000
       case default
          ITMFOR = KODFOR
       end select
       IBA = NINT((BA*BA_UNIT)/GROSPC)
       if (IWHO.ne.1) then
          TEMBA = 0.
          do I = 1,ITRN
             TEMBA = TEMBA+0.0054542*DBH(I)*DBH(I)*PROB(I)
             40 continue
          end do
          IBA = NINT((TEMBA*BA_UNIT)/GROSPC)
       end if
       IKNT = ICYC+1
       ISITE = IFIX(SITEAR(ISISP)*HEIGHT_UNIT)
       if (LSTART) then
          KAGE = IAGE
       else
          if (IWHO .eq.1) then
             KAGE = IAGE + IY(IKNT) - IY(1)
          else
             KAGE = IAGE + IY(ICYC) - IY(1)
          end if
       end if
       write (KOLIST,2) IP,ICYC,JYR,NPLT,MGMID,VARACD,DAT,TIM,&
            &CLAB1(ITPLAB)(1:1),IFINT,XXWT,REV,CISN,&
            &KAGE,ITMFOR,FIAJSP(ISISP),ISITE,IPTINV,IBA,KSDI
       2 format (' -999',3I5,3(1X,A),5X,3(1X,A),I3,E14.7,2(1X,A),&
            &5X,I4,12X,I9,1X,A3,I5,I2,I3,I5)

       !  PROCESS TREELIST

       do ISPC = 1,CFG_MAXSP
          I1 = ISCT(ISPC,1)
          if (I1.eq.0) go to 60
          I2 = ISCT(ISPC,2)
          do I3 = I1,I2
             I = IND1(I3)
             if (ITPLAB .eq.1) then
                P = PROB(I) / GROSPC
                if (ICYC.gt.0) then
                   DP = WK2(I)/ GROSPC
                else
                   DP = 0.0
                end if
             else
                P = WK3(I)/GROSPC
                DP = 0.
                if (P .le.0.) go to 50
             end if
             IICR = ((ICR(I)-1)/10)+1
             if (IICR.gt.9) IICR = 9

             !   TRANSLATE TREE IDS FOR TREES THAT HAVE BEEN COMPRESSED OR
             !   GENERATED THROUGH THE ESTAB SYSTEM.

             if (IDTREE(I) .gt. IDCMP1) then
                if (IDTREE(I) .gt. IDCMP2) then
                   write(TID,'(''CM'',I6.6)') IDTREE(I)-IDCMP2
                else
                   write(TID,'(''ES'',I6.6)') IDTREE(I)-IDCMP1
                end if
             else
                write(TID,'(I8)') IDTREE(I)
             end if

             !  GET MISTLETOE RATING FOR CURRENT TREE RECORD.

             call MISGET(I,IDMR)

             !  SET CROWN WIDTH.

             CW = CRWDTH(I)

             !  DECODE DEFECT AND ROUND OFF POINT BAL.

             ICDF = (DEFECT(I)-((DEFECT(I)/10000)*10000))/100
             IBDF = DEFECT(I)-((DEFECT(I)/100)*100)
             NCFDEF(I) = ICDF
             NBFDEF(I) = IBDF
             IPTBAL = NINT(PTBALT(I)*BA_UNIT)

             !  CYCLE 0, PRINT INPUT DG ONLY

             DGI = DG(I)
             if (LSTART) DGI = WORK1(I)

             if (IDG.eq.0.or. IDG.eq.2) then
                if (DGI .gt.0..and.&
                     &((DGI/BRATIO(ISP(I),DBH(I)-DG(I),HT(I)).lt.DBH(I)))) then
                   PDBHI = DBH(I)-(DG(I)/BRATIO(ISP(I),DBH(I)-DG(I),HT(I)))
                else
                   PDBHI = 0.
                end if
             else
                PDBHI = PDBH(I)
             end if
             PDBH(I) = 0.

             if (IHTG.eq.0.or. IHTG.eq.2) then
                if (HTG(I) .gt.0.) then
                   PHTI = HT(I)-HTG(I)
                else
                   PHTI = 0.
                end if
             else
                PHTI = PHT(I)
             end if
             PHT(I) = 0.

             call WRITE_RECORD(I,TID,P,DP,DGI,CW,IDMR,IPTBAL,ICDF,IBDF,PDBHI,PHTI)
             50 continue
          end do
          60 continue
       end do

       !  FOR CYCLE 0 LIST, PRINT DEAD TREES WHICH WERE PRESENT IN
       !  THE INVENTORY DATA AT THE BOTTOM OF THE FVSSTAND LIST

       if (IREC2.gt.CFG_MAXTRE .or. ITPLAB.eq.2) go to 200
       do I = IREC2,CFG_MAXTRE
          P = (PROB(I) / GROSPC) / (FINT/FINTM)
          IICR = ((ICR(I)-1)/10)+1
          if (IICR.gt.9) IICR = 9
          write(TID,'(I8)') IDTREE(I)

          !     GET MISTLETOE RATING FOR CURRENT TREE RECORD.

          call MISGET(I,IDMR)

          !     SET CROWN WIDTH.

          CW = CRWDTH(I)

          !     DECODE DEFECT AND ROUND OFF POINT BAL.

          ICDF = (DEFECT(I)-((DEFECT(I)/10000)*10000))/100
          IBDF = DEFECT(I)-((DEFECT(I)/100)*100)
          NCFDEF(I) = ICDF
          NBFDEF(I) = IBDF
          IPTBAL = NINT(PTBALT(I)*BA_UNIT)

          !  CYCLE 0, PRINT INPUT DG ONLY, UNLESS DIRECTED TO PRINT ESTIMATES.

          DGI = DG(I)
          if (ICYC.eq.0.and. TEM(6).eq.0) DGI = WORK1(I)
          PDBHI = 0.
          PHTI = 0.

          !  PUT PROB IN MORTALITY COLUMN

          DP = P
          P = 0.

          call WRITE_RECORD(I,TID,P,DP,DGI,CW,IDMR,IPTBAL,ICDF,IBDF,PDBHI,PHTI)
          150 continue
       end do

       200 continue
    end do

    220 continue
    return
  end subroutine FVSSTD_FAMILY

  subroutine WRITE_RECORD(I,TID,P,DP,DGI,CW,IDMR,IPTBAL,ICDF,IBDF,PDBHI,PHTI)
    use VARCFG_MOD, only: CFG_LMETRICVAR
    use FVSSTD_STATE_MOD, only: KOLIST
    use METRIC_MOD, only: INTOCM, FTTOM, ACRTOHA, FT3TOM3
    use STDSTK_MOD, only: NBFDEF, NCFDEF, PMRBFV, PMRCFV, PTOCFV, PSCFV
    use ARRAYS_MOD, only: ABIRTH, BFV, CFV, DBH, HT, HTG, ICR, IMC, ISP, ISPECL, ITRE, ITRUNC, &
         &MCFV, NORMHT, PCT, SCFV, WK1, YRDLOS
    use PLOT_MOD, only: NSP, IPVEC
    use CONTRL_MOD, only: VARACD
    implicit none

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer, intent(in) :: I,IDMR,IPTBAL,ICDF,IBDF
    character(len=8), intent(in) :: TID
    real, intent(in) :: P,DP,DGI,CW,PDBHI,PHTI
    integer :: ITOPHT,INORHT
    real    :: RTCUFV,RMCUFV,RPTOCFV,RMRCFV
    real    :: AREA_UNIT,DBH_UNIT,HEIGHT_UNIT,VOLUME_UNIT   ! metric conversions; 1 in the U.S.
    character(len=4) :: DENSITY

    AREA_UNIT = 1.0
    DBH_UNIT = 1.0
    HEIGHT_UNIT = 1.0
    VOLUME_UNIT = 1.0
    ITOPHT = (ITRUNC(I)+5)/100
    INORHT = (NORMHT(I)+5)/100
    if (CFG_LMETRICVAR) then
       AREA_UNIT = ACRtoHA
       DBH_UNIT = INtoCM
       HEIGHT_UNIT = FTtoM
       VOLUME_UNIT = FT3toM3
       ITOPHT = NINT(FLOAT(ITRUNC(I)+5)*.01*FTtoM)
       INORHT = NINT(FLOAT(NORMHT(I)+5)*.01*FTtoM)
    end if

    !     USING REPORTED TOTAL AND MERCHANTABLE CUBIC FOOT VOLUMES TO MAINTAIN
    !     HISTORIC DIFFERENCE BETWEEN EASTERN AND WESTERN VARIANT VOLUME REPORTING

    select case (VARACD)
    case ('CS','LS','NE','SN')
       RTCUFV = MCFV(I)
       RMCUFV = SCFV(I)
       RPTOCFV = PMRCFV(I)
       RMRCFV = PSCFV(I)
    case default
       RTCUFV = CFV(I)
       RMCUFV = MCFV(I)
       if (CFG_LMETRICVAR) RMCUFV = WK1(I)
       RPTOCFV = PTOCFV(I)
       RMRCFV = PMRCFV(I)
    end select

    !     DENSE RECORDS KEEP TWO DECIMALS. THE LIMIT IS IN TREES PER ACRE, ALSO
    !     FOR BC AND ON (BUG 146).

    DENSITY = 'F8.2'
    if (P.lt.9999.9995.and. DP.lt.9999.9995) DENSITY = 'F8.3'

    !     ONTARIO'S ALTERNATE VOLUME METHODS DIVIDE BFV BY FT3toM3 IN VOLS TO
    !     COMPENSATE FOR THE CONVERSION HERE.

    write(KOLIST,'(1X,A8,1X,I4,1X,A2,I3,2(1X,I2),1X,I3,2(1X,'//DENSITY//'),&
         &1X,F5.1,1X,F5.2,1X,F5.1,1X,F4.1,1X,I2,1X,F4.1,1X,I2,&
         &1X,F6.2,1X,I5,1X,F6.1,1X,F6.1,1X,F7.1,1X,I2,1X,I2,&
         &1X,I3,&
         &1X,F5.1,1X,F5.1,1X,F6.1,1X,F6.1,1X,F7.1,1X,I2,1X,I2,&
         &1X,F7.5,1X,I5,1X,F6.0,1X,I8)')&
         &TID,I,NSP(ISP(I),1)(1:2),ISP(I),IMC(I),ISPECL(I),ITRE(I),&
         &P/AREA_UNIT,DP/AREA_UNIT,DBH(I)*DBH_UNIT,DGI*DBH_UNIT,&
         &HT(I)*HEIGHT_UNIT,HTG(I)*HEIGHT_UNIT,ICR(I),CW*HEIGHT_UNIT,&
         &IDMR,PCT(I),IPTBAL,RTCUFV*VOLUME_UNIT,RMCUFV*VOLUME_UNIT,&
         &BFV(I)*VOLUME_UNIT,ICDF,IBDF,ITOPHT,PDBHI*DBH_UNIT,&
         &PHTI*HEIGHT_UNIT,RPTOCFV*VOLUME_UNIT,RMRCFV*VOLUME_UNIT,&
         &PMRBFV(I)*VOLUME_UNIT,NCFDEF(I),NBFDEF(I),YRDLOS(I),INORHT,&
         &ABIRTH(I),IPVEC(ITRE(I))
  end subroutine WRITE_RECORD

end module FVSSTD_FAMILY_MOD
