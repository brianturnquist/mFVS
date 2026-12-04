!====================!
!   vbase : sumout   !
!====================!
! VBASE $Id$
! AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT,
! UT, WC, WS implementation of SUMOUT (MOD12 + SP10), renamed SUMOUT_VBASE.
! Each of these variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/sumout_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module SUMOUT_VBASE_MOD
  implicit none
  private
  public :: SUMOUT_VBASE

contains

  subroutine SUMOUT_VBASE(IOSUM,I20,ICALLF,JOPRT,JSTND2,JSUM2,&
       &LENG,MGMID,NPLT,SAMWT,ITITLE,IPTINV)
    use CMDLINE_MOD, only: fvsGetKeywordFileName
    use GRDTIM_MOD, only: GRDTIM
    use ISTLNB_MOD, only: ISTLNB
    use REVISE_MOD, only: REVISE
    use SUMOUTREC_MOD, only: SUMOUTREC
    use DBSSUMRY_MOD, only: DBSSUMRY
    use SUMTAB_MOD, only: IBTAVH, IBTCCF, IOLDBA, ISDI, ISDIAT, BCYMAI, QDBHAT, QSDBT
    use CONTRL_MOD, only: VARACD
    implicit none

    !     WRITES SUMMARY OUTPUT.

    !     IOSUM = THE SUMMARY OUTPUT ARRAY FROM THE PROGNOSIS MODEL.
    !              1: YEAR
    !              2: AGE
    !              3: TREES/ACRE                     START OF PERIOD
    !              4: TOTAL CU FT                    START OF PERIOD
    !              5: MERCH CU FT                    START OF PERIOD
    !              6: MERCH BD FT                    START OF PERIOD
    !     *        6: MERCH BD FT (SAWLOG)           START OF PERIOD
    !              7: REMOVED TREES/ACRE
    !              8: REMOVED TOTAL CU FT
    !              9: REMOVED MERCH CU FT
    !             10: REMOVED MERCH BD FT
    !     *       10: REMOVED MERCH BD FT (SAWLOG)
    !             11: BASAL AREA/ACRE                AFTER TREATMENT
    !             12: CCF                            AFTER TREATMENT
    !             13: AVERAGE DOMINANT HEIGHT        AFTER TREATMENT
    !             14: PERIOD LENGTH (YEARS)
    !             15: ACCRETION (ANNUAL IN CU FT/ACRE)
    !             16: MORTALITY (ANNUAL IN CU FT/ACRE)
    !             17: SAMPLE WEIGHT
    !             18: FOREST COVER TYPE CODE
    !             19: SIZE CLASS
    !             20: STOCKING CLASS
    !             21: CUBIC SAW VOLUME               START OF PERIOD
    !             22: REMOVED CUBIC SAW VOLUME

    !     ICALLF= CALL FLAG, 0=NORMAL
    !     JSTND2= DATA SET REFERENCE NUMBER FOR 'PRINTED' COPY (WITH
    !             HEADINGS AND CARRAGE CONTROL BYTE).  IF JSTND2=0, NO
    !             DATA WILL BE WRITTEN.
    !     JOPRT = PRINTER OUTPUT FOR MESSAGES.
    !     JSUM2 = DATA SET REFERENCE NUMBER FOR 'NON-PRINTED' COPY (WITH
    !             OUT HEADINGS, NO CARRAGE CONTROL BYTE). IF JSUM2=0,
    !             NO DATA WILL BE WRITTEN.
    !     LENG   = NUMBER OF ROWS (ENTRIES) IN IOSUM.
    !     MGMID = MANAGEMENT IDENTIFICATION FIELD. ASSUMED ALPHANUMERIC.
    !     NPLT  = PLOT IDENTIFICATION FIELD. ASSUMED ALPHANUMERIC.
    ! NOTE: * Indicates R8 and R9 specific (CS, LS, NE, OZ, SE, SN)

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    logical :: LCONN,LDSK,LPRT

    character(len=11) :: CISN
    character(len=10) :: DAT
    character(len=72) :: ITITLE
    character(len=4) :: MGMID
    character(len=26) :: NPLT
    character(len=250) :: RECORD
    character(len=10) :: REV
    character(len=8) :: TIM

    integer :: I,I12,I20,ICALLF,II,JOPRT,JSTND2,JSUM2,K,LENG

    integer*4 :: IPTINV

    integer*4 :: IOSUM(I20,LENG)

    real    :: SAMWT

    !     STEP1: SET SWITCHES.

    LPRT = JSTND2.gt.0
    LDSK = JSUM2.gt.0
    if (.not. (LPRT.or.LDSK)) return

    !  SET OLD PPE VARIABLE TO BLANK, BUT KEEP TO PRESERVE HEADER FORMAT

    CISN = '           '

    call REVISE (VARACD,REV)
    call GRDTIM (DAT,TIM)

    if (LDSK) then
       inquire(UNIT = JSUM2,opened = LCONN)
       if (.not.LCONN) then
          call fvsGetKeywordFileName(RECORD,len(RECORD),II)
          if (RECORD.ne.' ') then
             II = index(RECORD,".k")
             if (II == 0) II = index(RECORD,".K")
             if (II == 0) II = len_trim(RECORD)
             RECORD = TRIM(RECORD(:II-1))//".sum"
             open(UNIT = JSUM2,FILE = TRIM(RECORD),STATUS = 'replace')
          end if
       end if
       write (JSUM2,2) LENG,NPLT,MGMID,SAMWT,VARACD,DAT,TIM,&
            &REV,CISN,IPTINV
       2 format ('-999',I5,1X,A26,1X,A4,E15.7,5(1X,A),I3)
    end if

    !     STEP2: WRITE VARIANT SPECIFIC HEADING.
    !            SKIP A FEW LINES, DO NOT START A NEW PAGE.

    if (LPRT) then
       write (JSTND2,5) NPLT,MGMID,ITITLE(1:ISTLNB(ITITLE))
       5 format(/'STAND ID: ',A26,4X,'MGMT ID: ',A4,4X,A/)

       select case (VARACD)

          !  WRITE HEADER FOR CS, LS, NE, SN

          !       CASE ('CS','LS','NE','SN')
          !       WRITE (JSTND2,12)
          !   12  FORMAT(//32X,'SUMMARY STATISTICS (PER ACRE OR STAND BASED ON TOTAL
          !      & STAND AREA)',/,
          !      &  134(1H-),/15X,'START OF SIMULATION PERIOD',21X,'REMOVALS',13X,
          !      &  'AFTER TREATMENT',4X,'GROWTH THIS PERIOD',/9X,45(1H-),1X,
          !      &  23(1H-),1X,21(1H-),2X,18(1H-),3X,'MAI  ------',/9X,
          !      &  'NO OF',14X,'TOP',
          !      &  6X,'MERCH SAWLG SAWLG NO OF MERCH SAWLG SAWLG',14X,'TOP  RES  ',
          !      &  'PERIOD ACCRE MORT   MERCH FOR SS',/,
          !      &  'YEAR AGE TREES  BA  SDI CCF ',
          !      &  'HT  QMD  CU FT CU FT BD FT TREES CU FT CU FT BD FT  BA  SDI ',
          !      &  'CCF HT   QMD  YEARS   PER  YEAR   CU FT TYP ZT',
          !      &  /'---- --- ----- ',
          !      &  '--- ---- --- --- ---- ',7('----- '),'--- ---- --- --- ----  ',
          !      &  '------ ---- -----   ----- ------')

          !  WRITE HEADER FOR ALL OTHER VARIANTS

       case default
          write (JSTND2,14)
          14 FORMAT(//41X,'SUMMARY STATISTICS (PER ACRE OR STAND BASED ON TOTAL&
               & STAND AREA)',/,&
               &146(1H-),/22X,'START OF SIMULATION PERIOD',23X,'REMOVALS',15X,&
               &'AFTER TREATMENT',5X,'GROWTH THIS PERIOD',/9X,51(1H-),1X,&
               &29(1H-),1X,21(1H-),2X,18(1H-),3X,'MAI  ------',/9X,&
               &'NO OF',14X,'TOP',&
               &6X,'TOTAL MERCH SAWLG MERCH NO OF TOTAL MERCH SAWLG MERCH',14X,&
               &'TOP  RES  PERIOD ACCRE MORT   MERCH FOR SS',/,&
               &'YEAR AGE TREES  BA  SDI CCF ',&
               &'HT  QMD  CU FT CU FT CU FT BD FT TREES CU FT CU FT CU FT ',&
               &'BD FT  BA  SDI ',&
               &'CCF HT   QMD  YEARS   PER  YEAR   CU FT TYP ZT',&
               &/'---- --- ----- ',&
               &'--- ---- --- --- ---- ',9('----- '),'--- ---- --- --- ----  ',&
               &'------ ---- -----   ----- ------')
       end select
    end if

    !     STEP3: LOOP THRU ALL ROWS IN IOSUM...WRITE OUTPUT.

    !  THIS STEP TAKES JUST THE FIRST 12 ITEMS IN THE IOSUM ARRAY

    I12 = I20-8
    do I = 1,LENG

       if (LPRT) call SUMOUTREC(JSTND2,IOSUM,I20,LENG,I)
       if (LDSK) call SUMOUTREC(JSUM2,IOSUM,I20,LENG,I)

       !      CALL THE DBSSUMRY FOR POPULATING THE DATABASE WITH
       !      THE SUMMARY INFORMATION

       if (ICALLF.eq.0) call DBSSUMRY(IOSUM(1,I),&
            &IOSUM(2,I),NPLT,IOSUM(3,I),IOLDBA(I),&
            &ISDI(I),IBTCCF(I),IBTAVH(I),QSDBT(I),IOSUM(4,I),IOSUM(5,I),&
            &IOSUM(21,I),&
            &IOSUM(6,I),IOSUM(7,I),IOSUM(8,I),IOSUM(9,I),&
            &IOSUM(22,I),IOSUM(10,I),&
            &IOSUM(11,I),ISDIAT(I),IOSUM(12,I),IOSUM(13,I),QDBHAT(I),&
            &IOSUM(14,I),IOSUM(15,I),IOSUM(16,I),BCYMAI(I),IOSUM(18,I),&
            &IOSUM(19,I),IOSUM(20,I))

       50 continue
    end do

    if (.not.LDSK) return

    write (JOPRT,60) LENG,JSUM2
    60 format(/'NOTE:',I3,' LINES OF SUMMARY DATA HAVE BEEN WRITTEN',&
         &' TO THE FILE REFERENCED BY LOGICAL UNIT',I3)

    return
  end subroutine SUMOUT_VBASE

end module SUMOUT_VBASE_MOD
