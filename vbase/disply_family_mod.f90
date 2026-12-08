!========================================================!
!   Print stand statistics and load the summary output   !
!========================================================!
! BC and ON print metric units, and no cubic sawlog volume.
!
! Upstream provenance (USDAForestService/ForestVegetationSimulator).
! Last reconciled upstream commit: 5d725206 (MRG04b).
!   DISPLY_METRIC  metric/vbase/disply.f  BC, ON
!   DISPLY_VBASE  vbase/disply.f  AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS
module DISPLY_FAMILY_MOD
  implicit none
  private
  public :: DISPLY_FAMILY

contains

  subroutine DISPLY_FAMILY
    use CMDLINE_MOD, only: fvsGetRtnCode
    use VARCFG_MOD, only: CFG_LMETRICVAR
    use METRIC_MOD, only: INTOCM, FTTOM, ACRTOHA, FT2PACRTOM2PHA, FT3PACRTOM3PHA
    use UNITS_MOD, only: IF_METRIC, UNIT_TEXT
    use DBSCARBBIOSUMRY_MOD, only: DBSCARBBIOSUMRY
    use SUMHED_MOD, only: SUMHED
    use DISPTREES_MOD, only: DISPTREES
    use DBSSUMRY_MOD, only: DBSSUMRY2
    use SUMOUT_MOD, only: SUMOUT
    use LBSPLW_MOD, only: LBSPLW
    use OPLIST_MOD, only: OPLIST
    use FORTYP_MOD, only: FORTYP
    use GROHED_MOD, only: GROHED
    use PRTEXM_MOD, only: PRTEXM
    use ECVOLS_MOD, only: ECEND, ECLBL
    use SCREEN_MOD, only: JOSCRN, LSCRN
    use OUTCOM_MOD, only: ITITLE, IONSP, IOSPAC, IOSPBR, IOSPBV, IOSPCT, IOSPCV, IOSPMC, &
         &IOSPMO, IOSPMR, IOSPRT, IOSPTT, IOSPTV, IOSPSC, IOSPSR, IOICR, IOSUM, OACC, OBFCUR, &
         &OBFREM, OCVCUR, OCVREM, OMCCUR, OMCREM, OMORT, ONTCUR, ONTREM, ONTRES, OSCCUR, &
         &OSCREM, OSPAC, OSPBR, OSPBV, OSPCT, OSPCV, OSPMC, OSPMO, OSPMR, OSPRT, OSPTT, OSPTV, &
         &OSPSC, OSPSR, DBHIO, DGIO, HTIO, PCTIO, PRBIO, TRTPA, TRTCUFT, TRMCUFT, TRBDFT, &
         &TRSCUFT
    use SUMTAB_MOD, only: MAIFLG, IBTAVH, IBTCCF, IOLDBA, ISDI, ISDIAT, TOTREM, BCYMAI, QDBHAT, &
         &QSDBT
    use ECON_MOD, only: LECON
    use ARRAYS_MOD, only: ABIRTH, DBH, ISP, PROB
    use PLOT_MOD, only: MGMID, NPLT, FIAJSP, IAGE, ICAGE, IFINT, IFORTP, IPTINV, ISTCL, ISZCL, &
         &ATAVD, ATAVH, ATBA, ATCCF, ATTPA, GROSPC, OLDAVH, OLDBA, OLDTPA, ORMSQD, RELDM1, SAMWT, &
         &SDIAC, SDIAC2, SDIBC, SDIBC2
    use CONTRL_MOD, only: VARACD, LBVOLS, LCVOLS, LMORT, LSTART, LSUMRY, LZEIDE, ICL6, ICYC, IFST, &
         &ITRN, JOSTND, JOSUM, JOTREE, NCYC, ITABLE, IY
    implicit none

    !  **DISPLY** PRINTS STAND AND TREE STATISTICS AT THE BEGINNING
    !  OF THE PROJECTION, AND AT THE END OF EACH CYCLE.  ESTIMATES
    !  STAND AGE IF MISSING FROM THE STNDINFO KEYWORD

    ! Common blocks
    include 'PRGPRM.f90'

    !  DIMENSIONS FOR INTERNAL VARIABLES (USED AS OUTPUT LABELS):

    ! Variables
    integer :: IRT,JYR,I,IOAGE,IKNT,IXF,IFIA,ISWT,J,ISNOFT
    integer :: IRTNCD
    real    :: DUM1,SUMAGE,AGEKNT,SDIBCTMP,SDIACTMP
    character(len=9) :: AT1
    character(len=9) :: AT2
    character(len=9) :: AT3
    character(len=9) :: AT4
    character(len=14) :: STD(4)

    !  UNITS: FACTORS FOR LENGTH AND FOR BASAL AREA AND VOLUME PER AREA, AND A
    !  DIVISOR FOR COUNTS PER AREA. ALL ARE 1 IN THE U.S. VARIANTS, WHICH LEAVES
    !  THE VALUES EXACTLY AS THEY ARE.

    real :: DIAMETER,HEIGHT,BASAL_AREA,VOLUME,AREA

    !  DATA STATEMENTS:

    data AT1/'REMOVAL  '/,AT2/'VOLUME:  '/,AT3/&
         &'RESIDUAL '/,AT4/'ACCRETION'/

    DIAMETER = IF_METRIC(1.0,INtoCM)
    HEIGHT = IF_METRIC(1.0,FTtoM)
    BASAL_AREA = IF_METRIC(1.0,FT2pACRtoM2pHA)
    VOLUME = IF_METRIC(1.0,FT3pACRtoM3pHA)
    AREA = IF_METRIC(1.0,ACRtoHA)

    !  IF ICL6 IS NEGATIVE,  PROJECTION IS COMPLETE AND WE NEED ONLY TO
    !  PRINT THE FINAL LINE FOR  THE SAMPLE TREE OUTPUT  (DISPLAYING
    !  STAND ATTRIBUTES FOLLOWING THINNING), AND THE FINAL LINE OF THE
    !  SUMMARY OUTPUT.   BRANCH TO STATEMENT 34.

    if (.not.LSTART.or.ITABLE(2).eq.1) go to 10
    IRT = 0
    !  DISCARD THE SAMPLE TREES OF A STAND THAT STOPPED BEFORE PRINTING THEM.

    rewind JOTREE
    write (JOTREE) IRT,NPLT,MGMID
    10 continue
    if (ICL6.lt.0) go to 34

    !  ASSIGN JYR.

    JYR = IY(ICYC+1)

    !   IF USER HAS SPECIFIED KEYWORDS THAT ALTER VOLUME EQUATION PARAMETERS
    !   (IE VOLUMME BFVOLUME,ETC) THEN PRINT LABEL THAT INDICATES USER
    !   SPECIFIED STANDARDS.  THESE LABLES ARE VARIANT SPECIFIC

    if (LCVOLS) then
       STD(1) = 'USER TOTAL'
       STD(2) = 'USER MERCH'
       STD(3) = 'USER CUBIC SAW'
    else
       STD(1) = 'TOTAL'
       STD(2) = 'MERCH'
       STD(3) = 'CUBIC SAW'
    end if

    if (LBVOLS) then
       STD(4) = 'USER MERCH'
    else
       STD(4) = 'MERCH'
    end if
    if (VARACD.eq.'ON') STD = ['GTV','GMV','   ','NMV']

    !  WRITE REMOVAL STATISTICS.  BYPASS IF LSTART IS TRUE OR NUMBER
    !  OF TREES REMOVED WAS LESS THAN OR EQUAL TO ZERO.
    !  SKIP PRINTING OF STAND COMPOSITION TABLE IF NOT WANTED.

    if (ITABLE(1) .eq.1) go to 32
    if (LSTART) go to 30
    if (ONTREM(7).le.0.0) go to 20
    write(JOSTND,9003)
    9003 format(/)
    call DISPTREES(JOSTND,AT1,ONTREM,OSPTT,IOSPTT)

    write(JOSTND,9005) AT2
    9005 format(6X,A9)
    call WRITE_VOLUME(STD(1),OCVREM,OSPTV,IOSPTV)
    if (CFG_LMETRICVAR) then

       !  THE SPECIES ARE THOSE OF THE TOTAL VOLUME (BUG 160), AND ON'S NET
       !  VOLUME IS THE MERCHANTABLE VOLUME (BUG 161).

       call WRITE_VOLUME(STD(2),OMCREM,OSPMR,IOSPTV)
       if (VARACD.eq.'ON') call WRITE_VOLUME(STD(4),[OBFREM(1:6),OMCREM(7)])
    else
       call WRITE_VOLUME(STD(2),OMCREM,OSPMR,IOSPMR)
       call WRITE_VOLUME(STD(3),OSCREM,OSPSR,IOSPSR)
       call WRITE_VOLUME(STD(4),OBFREM,OSPBR,IOSPBR,' BDFT    ')
    end if
    write(JOSTND,9003)
    call DISPTREES(JOSTND,AT3,ONTRES,OSPRT,IOSPRT)

    !  WRITE ACCRETION AND MORTALITY STATISTICS.  BYPASSED IF LSTART
    !  IS TRUE. IF MORTALITY FUNCTIONS HAVE BEEN MODIFIED BY CERTAIN
    !  KEYWORDS THEN CHANGE LABEL FROM 'MORTALITY' TO 'USER MORT'.

    20 continue
    write(JOSTND,9003)
    call WRITE_CHANGE(AT4,OACC,OSPAC,IOSPAC)
    if (LMORT) then
       call WRITE_CHANGE('USER MORT',OMORT,OSPMO,IOSPMO)
    else
       call WRITE_CHANGE('MORTALITY',OMORT,OSPMO,IOSPMO)
    end if

    !  WRITE CURRENT STAND STATISTICS.

    30 continue
    write(JOSTND,9003)
    write(JOSTND,9007) JYR,ONTCUR(1:6)*DIAMETER,ONTCUR(7)/AREA,(OSPCT(I),IOSPCT(I),I = 1,4)
    9007 format(/I4,'  TREES',T19,5F7.1,F8.1,F9.0,' TREES   ',&
         &3(F5.0,'% ',A3,','),F5.0,'% ',A3)
    write(JOSTND,9005) AT2
    call WRITE_VOLUME(STD(1),OCVCUR,OSPCV,IOSPCV)
    call WRITE_VOLUME(STD(2),OMCCUR,OSPMC,IOSPMC)
    if (.not.CFG_LMETRICVAR) then
       call WRITE_VOLUME(STD(3),OSCCUR,OSPSC,IOSPSC)
       call WRITE_VOLUME(STD(4),OBFCUR,OSPBV,IOSPBV,' BDFT    ')
    else if (VARACD.eq.'ON') then
       call WRITE_VOLUME(STD(4),OBFCUR,OSPBV,IOSPBV)
    end if
    32 continue

    !  WRITE OUTPUT FOR SAMPLE TREES.  FIRST, OUTPUT STAND CONDITIONS
    !  FOR PREVIOUS CYCLE.  BYPASS IF LSTART IS TRUE. ALSO SKIP TREE
    !  DATA IF TABLE IS NOT DESIRED.

    if (LSTART) go to 39
    34 continue
    IOAGE = IAGE+IY(ICYC)-IY(1)
    if (ITABLE(2) .eq.1) go to 41

    !  GO TO STATEMENT 35 AND WRITE BOTH PRE AND POST THINNING STATISTICS
    !  IF THINNING OCCURRED IN PREVIOUS CYCLE.

    if (ONTREM(7).gt.0.0) go to 35
    IRT = 1
    write(JOTREE) IRT,IOAGE,ORMSQD*DIAMETER,OLDTPA/AREA,OLDBA*BASAL_AREA,&
         &OLDAVH*HEIGHT,RELDM1
    go to 36
    35 continue
    IRT = 2
    write(JOTREE) IRT,IOAGE,ORMSQD*DIAMETER,OLDTPA/AREA,OLDBA*BASAL_AREA,&
         &OLDAVH*HEIGHT,RELDM1
    IRT = 3
    write(JOTREE) IRT,ATAVD*DIAMETER,ATTPA/AREA,ATBA*BASAL_AREA,ATAVH*HEIGHT,ATCCF
    36 continue

    !  IF ICL6.LT.0 BRANCH TO STMT. 90 TO LOAD LAST LINE OF SUMMARY OUTPUT

    if (ICL6.lt.0) go to 90

    !  WRITE YEAR  AND PERIOD LENGTH.

    39 continue
    if (ITABLE(2).eq.1)go to 41

    !  IF SAMPLE TREES WERE RESELECTED THIS CYCLE (IFST=99), THEN SET
    !  SIGN OF YEAR NEGETIVE.

    I = JYR
    if (IFST.eq.0) goto 40
    IFST = 0
    if (LSTART) goto 40
    I = -I
    40 continue
    IRT = 4
    write(JOTREE) IRT,I,IFINT

    !  WRITE EXAMPLE TREE DATA.

    IRT = 5
    write(JOTREE) IRT,IONSP,DBHIO*DIAMETER,HTIO*HEIGHT,IOICR,DGIO*DIAMETER,&
         &PCTIO,PRBIO/AREA
    41 continue

    !  LOAD THE ARRAY CONTAINING SUMMARY DATA.

    IKNT = ICYC+1

    !  CALCULATE FOREST TYPE (IFORTP), SIZE CLASS (ISZCL),
    !  AND STOCKING CLASS (ISTCL)

    DUM1 = 0.
    IXF = 2
    ISNOFT = IFORTP
    call FORTYP(IXF,DUM1)

    !  ESTIMATE STAND AGE FROM SIZE CLASS AND ABIRTH
    !  IF IT WAS MISSING FROM THE INPUT DATA, SET IT FROM THIS ESTIMATE..

    if (LSTART) then

       !  INITIALIZE THE SUM OF REMOVALS

       TRTPA = 0.
       TRTCUFT = 0.
       TRMCUFT = 0.
       if (.not.CFG_LMETRICVAR) TRSCUFT = 0.
       TRBDFT = 0.
       SUMAGE = 0.
       AGEKNT = 0.
       !*        WRITE(JOSTND,*)' IAGE,ISZCL,ITRN= ',IAGE,ISZCL,ITRN
       if (ISZCL.eq.0.or. ISZCL.gt.3) then
          ICAGE = 0
          go to 42
       else if (ISZCL .eq.3) then
          do I = 1,ITRN
             if (DBH(I).lt.5.) then
                SUMAGE = SUMAGE+ABIRTH(I)*PROB(I)
                AGEKNT = AGEKNT+PROB(I)
                !*            WRITE(JOSTND,*)' I,D,AGE,PROB,SUMAGE,AGEKNT= ',
                !*     &      I,DBH(I),ABIRTH(I),PROB(I),SUMAGE,AGEKNT
             end if
          end do
       else if (ISZCL .eq.2) then
          do I = 1,ITRN
             if (FIAJSP(ISP(I))(1:1).eq.'-') then
                IFIA = 998
             else
                read(FIAJSP(ISP(I)),'(I4)') IFIA
             end if
             if ((IFIA.lt.300..and. DBH(I).ge.5..and. DBH(I).lt.9.) .or.&
                  &(IFIA.ge.300..and. DBH(I).ge.5..and. DBH(I).lt.11.)) then
                SUMAGE = SUMAGE+ABIRTH(I)*PROB(I)
                AGEKNT = AGEKNT+PROB(I)
                !*            WRITE(JOSTND,*)' I,IFIA,D,AGE,PROB,SUMAGE,AGEKNT= ',
                !*     &      I,IFIA,DBH(I),ABIRTH(I),PROB(I),SUMAGE,AGEKNT
             end if
          end do
       else
          do I = 1,ITRN
             if (FIAJSP(ISP(I))(1:1).eq.'-') then
                IFIA = 998
             else
                read(FIAJSP(ISP(I)),'(I4)') IFIA
             end if
             if ((IFIA.lt.300..and. DBH(I).ge.9.) .or.&
                  &(IFIA.ge.300..and. DBH(I).ge.11.)) then
                SUMAGE = SUMAGE+ABIRTH(I)*PROB(I)
                AGEKNT = AGEKNT+PROB(I)
                !*            WRITE(JOSTND,*)' I,IFIA,D,AGE,PROB,SUMAGE,AGEKNT= ',
                !*     &      I,IFIA,DBH(I),ABIRTH(I),PROB(I),SUMAGE,AGEKNT
             end if
          end do
       end if
       if (AGEKNT.gt.0.) then
          !*        WRITE(JOSTND,*)' AGEKNT= ',AGEKNT
          ICAGE = IFIX(SUMAGE/AGEKNT)
       else
          ICAGE = 0
       end if
       !*        WRITE(JOSTND,*)' SUMAGE,AGEKNT,ICAGE= ',SUMAGE,AGEKNT,ICAGE

       !  REMOVE THE COMMENT CHARACTERS (C**) IN THE FOLLOWING STATEMENT
       !  TO ENABLE REPORTING THE INITIAL STAND AGE, AGECMP, (IF 0 IN STDINFO
       !  KEYWORD) IN THE SUMMARY STATISTICS TABLE.  DO **NOT** USE FOR THE
       !  FOLLOWING VARIANTS, AK, CI, IE, KT, NI, TT, UT, WS,
       !  WHICH DO NOT CONSISTENTLY USE SITE CURVES FOR HEIGHT GROWTH.

       !**        IF(IAGE .EQ. 0)IAGE=ICAGE
    end if
    42 continue

    IOSUM(01,IKNT) = IY(IKNT)
    IOSUM(03,IKNT) = INT(ONTCUR(7)/GROSPC+0.5)
    IOSUM(04,IKNT) = INT(OCVCUR(7)/GROSPC+0.5)
    IOSUM(05,IKNT) = INT(OMCCUR(7)/GROSPC+0.5)
    IOSUM(06,IKNT) = INT(OBFCUR(7)/GROSPC+0.5)
    if (.not.CFG_LMETRICVAR) IOSUM(21,IKNT) = INT(OSCCUR(7)/GROSPC+0.5)

    IOSUM(18,IKNT) = IFORTP
    IOSUM(19,IKNT) = ISZCL
    IOSUM(20,IKNT) = ISTCL

    !  IF LSTART IS TRUE,  DONT LOAD REMOVAL AND GROWTH STATISTICS.

    if (LSTART) go to 100

    !  ENTER HERE TO LOAD FINAL LINE OF SUMMARY OUTPUT.

    90 continue
    IKNT = ICYC
    IOSUM(02,IKNT) = IOAGE
    if (ONTREM(7).le.0.0) goto 91
    IOSUM(03,IKNT) = INT(OLDTPA/GROSPC+.5)
    IOSUM(11,IKNT) = INT(ATBA/GROSPC+0.5)
    IOSUM(12,IKNT) = INT(ATCCF/GROSPC+0.5)
    IOSUM(13,IKNT) = INT(ATAVH+0.5)
    QDBHAT(IKNT) = ATAVD
    SDIACTMP = SDIAC
    if (LZEIDE)SDIACTMP = SDIAC2
    ISDIAT(IKNT) = INT(SDIACTMP/GROSPC + 0.5)
    goto 92
    91 continue
    IOSUM(11,IKNT) = INT(OLDBA/GROSPC+0.5)
    IOSUM(12,IKNT) = INT(RELDM1/GROSPC+0.5)
    IOSUM(13,IKNT) = INT(OLDAVH+0.5)
    QDBHAT(IKNT) = ORMSQD
    SDIBCTMP = SDIBC
    if (LZEIDE)SDIBCTMP = SDIBC2
    ISDIAT(IKNT) = INT(SDIBCTMP/GROSPC + 0.5)
    92 continue
    SDIBCTMP = SDIBC
    if (LZEIDE)SDIBCTMP = SDIBC2
    ISDI(IKNT) = INT(SDIBCTMP/GROSPC + 0.5)
    IOSUM(07,IKNT) = INT(ONTREM(7)/GROSPC+0.5)
    IOSUM(08,IKNT) = INT(OCVREM(7)/GROSPC+0.5)
    IOSUM(09,IKNT) = INT(OMCREM(7)/GROSPC+0.5)
    if (.not.CFG_LMETRICVAR) IOSUM(22,IKNT) = INT(OSCREM(7)/GROSPC+0.5)
    IOSUM(10,IKNT) = INT(OBFREM(7)/GROSPC+0.5)

    !  SUM THE REMOVALS

    if (IKNT.le.NCYC) then
       TRTPA = TRTPA   + ONTREM(7)
       TRTCUFT = TRTCUFT + OCVREM(7)
       TRMCUFT = TRMCUFT + OMCREM(7)
       if (.not.CFG_LMETRICVAR) TRSCUFT = TRSCUFT + OSCREM(7)
       TRBDFT = TRBDFT  + OBFREM(7)
    end if
    IOSUM(14,IKNT) = IFINT
    IOSUM(15,IKNT) = INT(OACC(7)/GROSPC+0.5)
    IOSUM(16,IKNT) = INT(OMORT(7)/GROSPC+0.5)
    QSDBT(IKNT) = ORMSQD
    IOLDBA(IKNT) = INT(OLDBA/GROSPC + 0.5)
    IBTCCF(IKNT) = INT(RELDM1/GROSPC+0.5)
    IBTAVH(IKNT) = INT(OLDAVH+0.5)
    if (SAMWT .ge..99999) ISWT = IFIX(SAMWT+.0001)
    if (SAMWT .lt..99999) ISWT = IFIX(SAMWT*100000.+.5)
    IOSUM(17,IKNT) = ISWT
    100 continue
    if (ICL6.gt.0) go to 150

    !  PRINT THE EXAMPLE TREE RECORD AND STAND ATTRIBUTE TABLE.
    !  IF NOT DESIRED THEN SKIP.

    if (ITABLE(2) .eq.1) go to 125

    !  WRITE AN END OF FILE MARK ON SUMMARY TREE SCRATCH FILE.

    ENDFILE JOTREE
    call PRTEXM (JOTREE,JOSTND,ITITLE)
    call fvsGetRtnCode(IRTNCD)
    if (IRTNCD.ne.0) return
    125 continue

    !  PRINT THE SUMMARY OUTPUT

    do I = 7,10
       IOSUM(I,IKNT) = 0
       130 continue
    end do
    do I = 14,16
       IOSUM(I,IKNT) = 0
       140 continue
    end do

    !  LOAD FINAL MAI VALUE

    if ((MAIFLG .eq.0).and.(IOSUM(2,IKNT).gt.0.)) then
       BCYMAI(IKNT) = (IOSUM(5,IKNT)+TOTREM)/IOSUM(2,IKNT)
    else
       BCYMAI(IKNT) = 0.
    end if

    !     CALL **ECEND** TO OUTPUT LAST LINES OF ECONOMIC OUTPUT

    if (LECON) call ECEND
    I = 0
    if (LSUMRY) I = JOSUM

    !     SKIP PRINTING OF SUMMARY OUTPUT IF NOT DESIRED.

    J = JOSTND
    if (ITABLE(3).eq.1) J = 0
    call GROHED (JOSTND)
    call LBSPLW (JOSTND)
    call SUMOUT (IOSUM,size(IOSUM,1),0,JOSTND,J,I,IKNT,MGMID,NPLT,SAMWT,&
         &ITITLE,IPTINV)
    call OPLIST (.false.,NPLT,MGMID,ITITLE)

    !     CALL ECLBL TO OUTPUT ECONOMIC LABEL INFORMATION.

    if (LECON) call ECLBL
    150 continue
    if (LSTART.and.LSCRN) call SUMHED

    !  THE METRIC VALUES ARE NOT QUITE RIGHT, BECAUSE THEY CONVERT WHOLE U.S.
    !  NUMBERS. BC AND ON SHOW THE MERCHANTABLE VOLUME REMOVED, NOT BOARD FEET.

    if ((.not.LSTART).and.LSCRN)&
         &write (JOSCRN,170) IOSUM(1,IKNT),NINT(IOSUM(3,IKNT)/AREA),&
         &NINT(IOLDBA(IKNT)*BASAL_AREA),NINT(ISDI(IKNT)/AREA),&
         &NINT(IBTAVH(IKNT)*HEIGHT),QSDBT(IKNT)*DIAMETER,&
         &NINT(IOSUM(4,IKNT)*VOLUME),NINT(IOSUM(7,IKNT)/AREA),&
         &NINT(IOSUM(8,IKNT)*VOLUME),&
         &NINT(IOSUM(merge(9,10,CFG_LMETRICVAR),IKNT)*VOLUME),&
         &NINT(IOSUM(11,IKNT)*BASAL_AREA),NINT(ISDIAT(IKNT)/AREA),&
         &NINT(IOSUM(13,IKNT)*HEIGHT),QDBHAT(IKNT)*DIAMETER,&
         &NINT(IOSUM(15,IKNT)*VOLUME),NINT(IOSUM(16,IKNT)*VOLUME)
    170 format (I4,I6,3I4,F5.1,4I6,3I4,F5.1,I4,I4)
    if (.not.LSTART) then
       call DBSSUMRY2
       if (.not.CFG_LMETRICVAR) call DBSCARBBIOSUMRY
    end if

  contains

    !  WRITE A VOLUME: SIX DIAMETERS OF ITS DISTRIBUTION, THE TOTAL AND THE
    !  SHARES OF FOUR SPECIES.

    subroutine WRITE_VOLUME(LABEL,AMOUNT,SHARE,SPECIES,UNIT)
      character(len=14), intent(in) :: LABEL
      real, intent(in) :: AMOUNT(7)
      real, intent(in), optional :: SHARE(4)
      character(len=3), intent(in), optional :: SPECIES(4)
      character(len=9), intent(in), optional :: UNIT
      character(len=9) :: UNIT_NAME
      integer :: K

      UNIT_NAME = UNIT_TEXT(' CUFT    ',' CU M    ')
      if (present(UNIT)) UNIT_NAME = UNIT
      if (present(SHARE)) then
         write(JOSTND,10) LABEL,AMOUNT(1:6)*DIAMETER,AMOUNT(7)*VOLUME,&
              &UNIT_NAME,(SHARE(K),SPECIES(K),K = 1,4)
      else
         write(JOSTND,10) LABEL,AMOUNT(1:6)*DIAMETER,AMOUNT(7)*VOLUME,UNIT_NAME
      end if
      10 format(8X,A10,5F7.1,F8.1,F9.0,A,3(F5.0,'% ',A3,','),F5.0,'% ',A3)
    end subroutine WRITE_VOLUME

    !  WRITE ACCRETION OR MORTALITY IN THE SAME WAY.

    subroutine WRITE_CHANGE(LABEL,AMOUNT,SHARE,SPECIES)
      character(len=9), intent(in) :: LABEL
      real, intent(in) :: AMOUNT(7),SHARE(4)
      character(len=3), intent(in) :: SPECIES(4)
      integer :: K

      write(JOSTND,10) LABEL,AMOUNT(1:6)*DIAMETER,AMOUNT(7)*VOLUME,&
           &UNIT_TEXT(' CUFT/YR ',' CU M/YR '),(SHARE(K),SPECIES(K),K = 1,4)
      10 format(6X,A9,3X,5F7.1,F8.1,F9.0,A,3(F5.0,'% ',A3,','),F5.0,'% ',A3)
    end subroutine WRITE_CHANGE

  end subroutine DISPLY_FAMILY

end module DISPLY_FAMILY_MOD
