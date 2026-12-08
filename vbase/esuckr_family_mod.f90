!===================================!
!   Sprouts from stumps and roots   !
!===================================!
! Creates the sprouts of the trees cut at the start of the cycle and writes
! the sprout report, in metric units for BC and ON. AK, CI, EM, IE and KT use
! the full establishment model, whose ESSPRT also takes the number of sprout
! records.
!
! Upstream provenance (USDAForestService/ForestVegetationSimulator).
! Last reconciled upstream commit: 5d725206 (MRG03p).
!   ESUCKR_ESTB  estb/esuckr.f  AK, CI, EM, IE, KT
!   ESUCKR_METRIC  metric/strp/esuckr.f  BC, ON
!   ESUCKR_STRP  strp/esuckr.f  BM, CA, CR, CS, EC, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS
module ESUCKR_FAMILY_MOD
  implicit none
  private
  public :: ESUCKR_FAMILY

contains

  subroutine ESUCKR_FAMILY
    use DBSSPRT_MOD, only: DBSSPRT
    use VARCFG_MOD, only: CFG_LMETRICVAR, CFG_MAXTRE, CFG_NSPSPE, CFG_VARIANTCD
    use ESSIZE_MOD, only: ESSIZE
    use CWCALC_MOD, only: CWCALC
    use EXRD_MOD, only: RDESCP
    use EXMIST_MOD, only: MISPUTZ
    use ESSPRT_MOD, only: NSPREC, ESASID, ASSPTN, ESSPRT
    use ESCPRS_MOD, only: ESCPRS
    use DBCHK_MOD, only: DBCHK
    use OPFIND_MOD, only: OPFIND, OPGET, OPDONE
    use ESHOOT_MOD, only: ISHOOT, JSHAGE, ASBAR, ASTPAR, DSTUMP, PRBREM
    use ESCOMN_MOD, only: ISPSPE
    use ESHAP_MOD, only: IPRINT, ITRNRM, JOREGT
    use ESTREE_MOD, only: IESTAT
    use METRIC_MOD, only: FTTOM, ACRTOHA
    use STDSTK_MOD, only: NBFDEF, NCFDEF, PDBH, PHT, PMRBFV, PMRCFV, PTOCFV, PSCFV
    use VARCOM_MOD, only: PTBALT
    use ESNEWT_MOD, only: ESNEWT
    use ARRAYS_MOD, only: ABIRTH, BFV, CFV, CRWDTH, DBH, DEFECT, DG, HT, HTG, ICR, IDTREE, IMC, &
         &ISP, ISPECL, ITRE, ITRUNC, NORMHT, OLDPCT, OLDRN, PCT, PROB, WK1, WK2, WK4, ZRAND, &
         &MCFV, SCFV, CULL, DECAYCD, WDLDSTEM, ABVGRD_BIO, MERCH_BIO, CUBSAW_BIO, ABVGRD_CARB, &
         &MERCH_CARB, CUBSAW_CARB, CARB_FRAC, FOLI_BIO, FOLI_CARB
    use PLOT_MOD, only: MGMID, NPLT, NSP
    use CONTRL_MOD, only: VARACD, ICYC, ITRN, JOSTND, ISPGRP, IY
    implicit none

    !  CREATE STUMP & ROOT SPROUTS FROM TREES CUT AT BEGINNING OF CYCLE.
    !  ASSUMPTION: THE TREE LIST HAS BEEN COMPRESSED TO ABOUT 1/2 THE
    !  VALUE OF MAXTRE. COMPRS IS CALLED IN ESNUTR.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    logical :: DEBUG
    logical :: FULL_ESTAB                     ! full establishment model
    character(len=:), allocatable :: MARGIN   ! BC and ON start messages in column 2
    character(len=5) :: AREA_LABEL
    real    :: AREA_UNIT,HEIGHT_UNIT          ! hectares per acre, meters per foot; 1 in the U.S.
    character(len=3) :: CLABEL  ! DBSSPRT reads three characters (bug 77)
    character(len=3) :: FINAL
    integer :: NUMSPR,I,ICL,ISSP,IPLOT,ISPSTO,II,MXRR,J,MXTODO
    integer :: ITRGT,INDXAS
    integer*4 :: MDBH,INUMB,MSP
    integer :: ISHAG,NSPRT
    integer :: MYACTS(1),JJ,IDATE,IT
    integer :: NTODO,KDT,NP,IACTK,IDT,IGRP
    integer :: IULIM,IG,IGSP,IYEAR
    real    :: CRDUM,CW,TPATOT,PREM,DSTMP
    real    :: ASPRTR,WTAVEHT
    real    :: COUNTR(NSPSPE),TPASUM(NSPSPE),HTAVE(NSPSPE)
    real    :: PRMS(6),SPRMLT(NSPSPE,100),HTMSPR(NSPSPE,100),SMULT,HMULT
    real    :: DMIN(NSPSPE,100),DMAX(NSPSPE,100)

    !  DATA STATEMENTS

    data MDBH/10000000/,MSP/10000/,NUMSPR/2/
    data MYACTS/450/
    data FINAL/"ALL"/

    FULL_ESTAB = any(CFG_VARIANTCD.eq.['AK','CI','EM','IE','KT'])
    if (CFG_LMETRICVAR) then
       MARGIN = ' '
       AREA_LABEL = '/HA'
       AREA_UNIT = ACRtoHA
       HEIGHT_UNIT = FTtoM
    else
       MARGIN = ''
       AREA_LABEL = '/ACRE'
       AREA_UNIT = 1.0
       HEIGHT_UNIT = 1.0
    end if

    !  CHECK FOR DEBUG; IF NO TREES WERE REMOVED, THEN RETURN.

    call DBCHK (DEBUG,'ESUCKR',6,ICYC)
    if (ITRNRM.lt.1) go to 900

    !  INITIALIZE SCALARS AND ARRAYS

    do I = 1,CFG_NSPSPE
       COUNTR(I) = 0.0
       TPASUM(I) = 0.0
       HTAVE(I) = 0.0
       10 continue
    end do
    TPATOT = 0.0

    do I = 1,CFG_NSPSPE
       do J = 1,100
          SPRMLT(I,J) = 1.
          HTMSPR(I,J) = 1.
          DMIN(I,J) = 0.
          DMAX(I,J) = 0.
       end do
    end do
    HMULT = 1.
    SMULT = 1.

    !  PROCESS SPROUT KEYWORD OPTIONS.

    call OPFIND (1,MYACTS(1),NTODO)
    if (DEBUG) then
       if (FULL_ESTAB) then
          write (JOSTND,4) NTODO,ITRNRM
       else
          write (JOSTND,5) MARGIN,NTODO,ITRNRM
       end if
    end if
    4 format ('IN ESUCKR: OPTS NTODO,ITRNRM=',I2,2X,I2)
    5 format (A,'IN ESUCKR: OPTS NTODO,ITRNRM=',I2,2X,I4)
    if (NTODO.le.0)go to 60

    do IT = 1,NTODO
       call OPGET (IT,5,IDATE,IACTK,NP,PRMS)
       IDT = IDATE
       KDT = IY(ICYC)
       J = IFIX(PRMS(1))

       !  SPECIES GROUP

       if (J .lt.0) then
          IGRP = -J
          IULIM = ISPGRP(IGRP,1)+1
          do IG = 2,IULIM
             IGSP = ISPGRP(IGRP,IG)
             do JJ = 1,CFG_NSPSPE
                if (IGSP.eq.ISPSPE(JJ)) then
                   SPRMLT(JJ,IT) = PRMS(2)
                   HTMSPR(JJ,IT) = PRMS(3)
                   DMIN(JJ,IT) = PRMS(4)
                   DMAX(JJ,IT) = PRMS(5)
                end if
             end do
          end do

          !  ALL SPROUTABLE SPECIES

       else if (J .eq.0) then
          do JJ = 1,CFG_NSPSPE
             SPRMLT(JJ,IT) = PRMS(2)
             HTMSPR(JJ,IT) = PRMS(3)
             DMIN(JJ,IT) = PRMS(4)
             DMAX(JJ,IT) = PRMS(5)
          end do

          !  SINGLE SPECIES

       else
          do JJ = 1,CFG_NSPSPE
             if (J.eq.ISPSPE(JJ)) then
                SPRMLT(JJ,IT) = PRMS(2)
                HTMSPR(JJ,IT) = PRMS(3)
                DMIN(JJ,IT) = PRMS(4)
                DMAX(JJ,IT) = PRMS(5)
             end if
          end do
       end if
       call OPDONE(IT,IDT)
       50 continue
    end do

    60 continue

    !  DO LOOP FOR EACH TREE RECORD WITH REMOVALS

    do I = 1,ITRNRM
       INUMB = ISHOOT(I)
       ICL = INUMB/MDBH
       ISSP = INUMB/MSP - ICL*1000
       IPLOT = MOD(INUMB,MSP)
       PREM = PRBREM(I)
       ISHAG = JSHAGE(I)
       DSTMP = DSTUMP(I)

       !  IF AN INSIGNIFICANT AMOUNT OF A SPROUTING SPECIES WAS CUT,
       !  DO NOT GENERATE SPROUTS.  GED 4-8-97.

       if (.not.FULL_ESTAB) then
          if (DEBUG)write(JOSTND,*)'I,ITRNRM,DSTMP,PREM= ',&
               &I,ITRNRM,DSTMP,PREM
       end if
       if (PREM.lt.0.001)go to 500

       ISPSTO = ISSP
       do II = 1,CFG_NSPSPE
          if (ISSP.ne.II) go to 200
          ISSP = ISPSPE(II)
          go to 201
          200 continue
       end do
       write (JOREGT,1000) MARGIN,ISSP,ITRNRM
       1000 format(A,'IN ESPROT: NO SPECIES MATCH WHEN DECODING ISHOOT(',&
            &'ITRNRM). ISSP=',I5,'; ITRNRM=',I5)
       go to 900
       201 continue
       if (DEBUG) write(JOSTND,300) MARGIN,I,IPLOT,ISSP,ICL,PREM
       300 format(A,'IN ESUCKR: I=',I5,'; IPLOT=',I5,'; ISSP=',I5,&
            &'; ICL=',I5,'; PREM=',F6.2)

       !  MAKE SURE THAT THERE IS ROOM IN THE TREE LIST FOR SPROUTS.
       !  THE CALL TO RDESCP INSURES THAT THE SPACE REQUIRED IS BELOW THAT
       !  NEEDED BY THE ROOT DISEASE MODEL.  RDESCP RETURNS THE MAXIMUM
       !  NUMBER OF TREES THAT ROOT DISEASE CAN HANDLE.  IF RROT IS NOT
       !  BEING RUN, MXRR IS RETURNED AS MAXTRE.

       call RDESCP (CFG_MAXTRE, MXRR)

       !     SET SPROUT KEYWORD MULTIPLIERS BASED ON DBH RANGE

       SMULT = 1.
       HMULT = 1.
       do IT = 1,NTODO
          if ((DSTMP.ge.DMIN(ISPSTO,IT)).and.&
               &(DSTMP.lt.DMAX(ISPSTO,IT))) then
             SMULT = SPRMLT(ISPSTO,IT)
             HMULT = HTMSPR(ISPSTO,IT)
          end if
          450 continue
       end do
       if (DEBUG)write(JOSTND,*)'IT,ISPSTO,DSTMP,ISSP,SMULT= ',&
            &IT,ISPSTO,DSTMP,ISSP,SMULT

       !  IF SPROUT MULTIPLIER (SMULT) IS ZERO DO NOT ADD RECORDS TO TREE LIST

       if (SMULT.le.0.)goto 500

       !  DETERMINE THE NUMBER OF SPROUT RECORDS TO CREATE

       NSPRT = 0
       call NSPREC(VARACD,ISSP,NSPRT,DSTMP)
       NUMSPR = NSPRT
       if (DEBUG)write(JOSTND,*)MARGIN//'AFTER NSPREC NUMSPR = ',NUMSPR

       !  IF QUAKING ASPEN IS PART OF THIS VARIANT, DETERMINE THE TREES-PER-ACRE
       !  REPRESENTED BY EACH ASPEN CUT.

       INDXAS = 0
       ASPRTR = 0.
       call ESASID(VARACD,INDXAS)
       if (ISSP .eq. INDXAS) then
          call ASSPTN (ISHAG,ASBAR,ASTPAR,PREM,ASPRTR)
          PREM = ASPRTR
       end if
       if (DEBUG)write(JOSTND,*)MARGIN//'AFTER ASSPTN INDXAS,ASPRTR= ',&
            &INDXAS,ASPRTR

       !  CHECK TO SEE IF THERE ARE OTHER VARIANT AND SPECIES SPECIFIC RULES
       !  FOR THE TREES-PER-ACRE A SPROUT RECORD WILL REPRESENT

       IF(DEBUG)WRITE(JOSTND,*)'CALLING ESSPRT VARACD,ISSP,NUMSPR,PREM,  &
            &DSTMP= ',&
            &VARACD,ISSP,NUMSPR,PREM,DSTMP
       if (FULL_ESTAB) then
          call ESSPRT(VARACD,ISSP,NUMSPR,PREM,DSTMP)
       else
          call ESSPRT(VARACD,ISSP,PREM,DSTMP)
       end if
       if (DEBUG)write(JOSTND,*)'AFTER ESSPRT PREM= ',PREM

       !     IF TOO FEW TPA PREDICTED, DO NOT CREATE TREE RECORDS

       if (PREM .lt.0.001) then
          if (DEBUG)write(JOSTND,*)'***NO TREE RECORD CREATED***'
          go to 500
       end if

       !  CREATE SPROUT RECORDS

       do J = 1,NUMSPR
          if (ITRN.lt.MXRR) go to 100
          ITRGT = ITRNRM-I
          MXTODO = INT(real(MXRR)* 0.70)
          if (MXTODO.gt.ITRGT) ITRGT = MXTODO
          call ESCPRS (ITRGT,DEBUG)
          100 continue
          ITRN = ITRN+1
          call ESNEWT(ITRN)
          IMC(ITRN) = 2
          ISP(ITRN) = ISSP
          ITRE(ITRN) = IPLOT
          CFV(ITRN) = 0.0
          MCFV(ITRN) = 0.0
          SCFV(ITRN) = 0.0

          CULL(ITRN) = 0.
          DECAYCD(ITRN) = 0
          WDLDSTEM(ITRN) = 0
          ABVGRD_BIO(ITRN) = 0.
          ABVGRD_CARB(ITRN) = 0.
          MERCH_BIO(ITRN) = 0.
          MERCH_CARB(ITRN) = 0.
          CUBSAW_BIO(ITRN) = 0.
          CUBSAW_CARB(ITRN) = 0.
          FOLI_BIO(ITRN) = 0.
          FOLI_CARB(ITRN) = 0.
          CARB_FRAC(ITRN) = 0.

          ITRUNC(ITRN) = 0
          NORMHT(ITRN) = 0

          !  INSERT CODE TO CALCULATE DBH AND HEIGHT OF SPROUTS

          call ESSIZE(ISSP,ISHAG,PREM,SMULT,HMULT,DEBUG)

          !  CALCULATE A CROWN WIDTH FOR SPROUTS

          CRDUM = 1.
          call CWCALC(ISSP,PROB(ITRN),DBH(ITRN),HT(ITRN),CRDUM,&
               &ICR(ITRN),CW,0,JOSTND)
          CRWDTH(ITRN) = CW

          DG(ITRN) = 0.0
          HTG(ITRN) = 0.0
          PCT(ITRN) = 0.0
          OLDPCT(ITRN) = 0.0
          WK1(ITRN) = 0.0
          WK2(ITRN) = 0.
          WK4(ITRN) = 0.
          BFV(ITRN) = 0.0
          IESTAT(ITRN) = 0
          PTBALT(ITRN) = 0.
          IDTREE(ITRN) = 10000000+ICYC*10000+ITRN
          call MISPUTZ(ITRN,0)

          ABIRTH(ITRN) = ISHAG
          DEFECT(ITRN) = 0
          ISPECL(ITRN) = 0
          OLDRN(ITRN) = 0.
          PTOCFV(ITRN) = 0.
          PMRCFV(ITRN) = 0.
          PSCFV(ITRN) = 0.
          PMRBFV(ITRN) = 0.
          NCFDEF(ITRN) = 0
          NBFDEF(ITRN) = 0
          PDBH(ITRN) = 0.
          PHT(ITRN) = 0.
          ZRAND(ITRN) = -999.
          COUNTR(ISPSTO) = COUNTR(ISPSTO) +1.0
          TPASUM(ISPSTO) = TPASUM(ISPSTO) +PREM*SMULT
          TPATOT = TPATOT+PREM*SMULT
          HTAVE(ISPSTO) = HTAVE(ISPSTO) +HT(ITRN)
          499 continue
       end do
       500 continue
    end do
    if (IPRINT.ne.0) then
       write(JOREGT,1100) MARGIN,MARGIN,NPLT,MGMID,IY(ICYC+1)-1,AREA_LABEL
       1100 format(54('-'),/,A,'REGENERATION FROM STUMP & ROOT SPROUTS',&
            &//,A,'STAND ID: ',A26,'  MANAGEMENT CODE: ',A4,'  YEAR: ',I5,//,&
            &T14,'TREES  AVERAGE',/,T5,'SPECIES  ',A5,'  HEIGHT',/,T5,&
            &'-------  -----  -------')
       WTAVEHT = 0.0
       do I = 1,CFG_NSPSPE
          CLABEL = NSP(ISPSPE(I),1)(1:2)
          HTAVE(I) = HTAVE(I)/(COUNTR(I)+.00001)
          IYEAR = IY(ICYC+1)-1
          if (TPASUM(I).gt.0.0) then
             write(JOREGT,1200) CLABEL,TPASUM(I)/AREA_UNIT,HTAVE(I)*HEIGHT_UNIT
             1200 format(T8,A2,T13,F6.0,T21,F6.1)
             WTAVEHT = HTAVE(I)*TPASUM(I)+WTAVEHT
             call DBSSPRT(CLABEL,TPASUM(I)/AREA_UNIT,HTAVE(I)*HEIGHT_UNIT,&
                  &TPATOT/AREA_UNIT,WTAVEHT*HEIGHT_UNIT,1,IYEAR)
          end if
          700 continue
       end do
       if (TPATOT .eq.0.0) then
          WTAVEHT = 0.0
       else
          WTAVEHT = WTAVEHT/TPATOT
       end if
       call DBSSPRT(FINAL,TPASUM(1)/AREA_UNIT,HTAVE(1)*HEIGHT_UNIT,&
            &TPATOT/AREA_UNIT,WTAVEHT*HEIGHT_UNIT,2,IYEAR)
       write(JOREGT,1300) TPATOT/AREA_UNIT
       1300 format(T14,'-----',/,T13,F6.0,/,54('-') )
    end if
    900 continue
    ITRNRM = 0
    return
  end subroutine ESUCKR_FAMILY

end module ESUCKR_FAMILY_MOD
