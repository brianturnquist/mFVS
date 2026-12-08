!=================================!
!   metric/vdbsqlite : dbssumry   !
!=================================!
! METRIC-VDBSQLITE $Id$
! BC, ON implementation of DBSSUMRY, DBSSUMRY2 (MOD12 + SP10), renamed
! DBSSUMRY_METRIC, DBSSUMRY2_METRIC. Each of these variants' BINDIMPL routine
! binds them to the dispatcher in dispatch/dbssumry_mod.f90 when the program
! is loaded; callers use the dispatcher. The bodies are unchanged.
module DBSSUMRY_METRIC_MOD
  use DB_TEXT_MOD, only: SQL_TEXT
  implicit none
  private
  public :: DBSSUMRY_METRIC, DBSSUMRY2_METRIC

contains

  subroutine DBSSUMRY_METRIC(IYEAR,IAGE,NPLT,ITPA,IBA,ISDI,ICCF,&
       &ITOPHT,FQMD,ITCUFT,IMCUFT,IBDFT,IRTPA,IRTCUFT,IRMCUFT,IRBDFT,&
       &IATBA,IATSDI,IATCCF,IATTOPHT,FATQMD,IPRDLEN,IACC,IMORT,YMAI,&
       &IFORTP,ISZCL,ISTCL)
    use DBSCASE_MOD, only: DBSCASE
    use DBSSUMRYBIND_MOD, only: DBSSUMRYBIND
    use DB_STATE_MOD, only: ISUMARY, IOUTDBREF, CASEID
    use CONTRL_MOD, only: VARACD
    implicit none

    !     PURPOSE: TO POPULATE A DATABASE WITH THE PROGNOSIS MODEL
    !              OUTPUT.

    ! Common blocks
    include 'PRGPRM.f90'

    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_ADDCOLIFABSENT
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_BIND_DOUBLE
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_BIND_INT
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_BIND_TEXT
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_CLOSE
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_COLCNT
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_COLDOUBLE
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_COLINT
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_COLISNULL
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_COLNAME
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_COLREAL
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_COLTEXT
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_COLTYPE
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_ERRMSG
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_EXEC
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_FINALIZE
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_OPEN
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_PREPARE
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_RESET
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_STEP
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_TABLEEXISTS
#if !(_WIN64)
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_ADDCOLIFABSENT' :: FSQL3_ADDCOLIFABSENT
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_BIND_DOUBLE'    :: FSQL3_BIND_DOUBLE
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_BIND_INT'       :: FSQL3_BIND_INT
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_BIND_TEXT'      :: FSQL3_BIND_TEXT
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_CLOSE'          :: FSQL3_CLOSE
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_COLCNT'         :: FSQL3_COLCNT
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_COLDOUBLE'      :: FSQL3_COLDOUBLE
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_COLINT'         :: FSQL3_COLINT
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_COLISNULL'      :: FSQL3_COLISNULL
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_COLNAME'        :: FSQL3_COLNAME
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_COLREAL'        :: FSQL3_COLREAL
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_COLTEXT'        :: FSQL3_COLTEXT
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_COLTYPE'        :: FSQL3_COLTYPE
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_ERRMSG'         :: FSQL3_ERRMSG
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_EXEC'           :: FSQL3_EXEC
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_FINALIZE'       :: FSQL3_FINALIZE
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_OPEN'           :: FSQL3_OPEN
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_PREPARE'        :: FSQL3_PREPARE
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_RESET'          :: FSQL3_RESET
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_STEP'           :: FSQL3_STEP
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_TABLEEXISTS'    :: FSQL3_TABLEEXISTS 
#endif

    ! Variables
    integer :: IYEAR,IAGE,IPRDLEN,IACC,IMORT,ITPA,IBA,ISDI,ICCF,ITOPHT,ITCUFT,IMCUFT,IBDFT,IRTPA,&
         &IRTCUFT,IRMCUFT,IRBDFT,IATBA,IATSDI,IATCCF,IATTOPHT,IFORTP,ISZCL,ISTCL
    integer :: ColNumber,iRet
    double precision :: FQMDB,FATQMDB,YMAIB
    real    :: FQMD,FATQMD,YMAI
    character(len=2000) :: SQLStmtStr
    character(len=32) :: CVOLS,RVOLS
    character(len=*) :: NPLT

    !OMMONS END

    integer :: fsql3_tableexists,fsql3_exec,fsql3_bind_int,fsql3_step,fsql3_prepare,fsql3_bind_double,&
         &fsql3_finalize

    if (ISUMARY.ne.1) return

    call DBSCASE(1)

    !     DEFINE TAABLENAME

    if ((VARACD .eq. 'CS') .or. (VARACD .eq. 'LS') .or.&
         &(VARACD .eq. 'NE') .or. (VARACD .eq. 'SN') .or.&
         &(VARACD .eq. 'ON')) then
       iRet = fsql3_tableexists(IoutDBref,&
            &'FVS_Summary_East_Metric'//CHAR(0))
    else
       iRet = fsql3_tableexists(IoutDBref,'FVS_Summary_Metric'//CHAR(0))
    end if
    if (iRet.eq.0) then

       !       EASTERN VARIANT VOLUME NOMENCLATURE

       if ((VARACD .eq. 'CS') .or. (VARACD .eq. 'LS') .or.&
            &(VARACD .eq. 'NE') .or. (VARACD .eq. 'SN') .or.&
            &(VARACD .eq. 'ON')) then

          SQLStmtStr = 'CREATE TABLE FVS_Summary_East_Metric('//&
               &'CaseID text not null,'//&
               &'StandID text not null,'//&
               &'Year int,'//&
               &'Age int,'//&
               &'Tph int,'//&
               &'BA int,'//&
               &'SDI int,'//&
               &'CCF int,'//&
               &'TopHt int,'//&
               &'QMD real,'//&
               &'TCuM int,'//&
               &'MCuM int,'//&
               &'CCuM int,'//&
               &'RTph int,'//&
               &'RTCuM int,'//&
               &'RMCuM int,'//&
               &'RCCuM int,'//&
               &'ATBA int,'//&
               &'ATSDI int,'//&
               &'ATCCF int,'//&
               &'ATTopHt int,'//&
               &'ATQMD real,'//&
               &'PrdLen int,'//&
               &'Acc int,'//&
               &'Mort int,'//&
               &'MAI real,'//&
               &'ForTyp int,'//&
               &'SizeCls int,'//&
               &'StkCls int);'//CHAR(0)
       else

          !       WESTERN VARIANT VOLUME NOMENCLATURE

          SQLStmtStr = 'CREATE TABLE FVS_Summary_Metric('//&
               &'CaseID text not null,'//&
               &'StandID text not null,'//&
               &'Year int,'//&
               &'Age int,'//&
               &'Tph int,'//&
               &'BA int,'//&
               &'SDI int,'//&
               &'CCF int,'//&
               &'TopHt int,'//&
               &'QMD real,'//&
               &'TCuM int,'//&
               &'MCuM int,'//&
               &'BdNA int,'//&
               &'RTph int,'//&
               &'RTCuM int,'//&
               &'RMCuM int,'//&
               &'RBdNA int,'//&
               &'ATBA int,'//&
               &'ATSDI int,'//&
               &'ATCCF int,'//&
               &'ATTopHt int,'//&
               &'ATQMD real,'//&
               &'PrdLen int,'//&
               &'Acc int,'//&
               &'Mort int,'//&
               &'MAI real,'//&
               &'ForTyp int,'//&
               &'SizeCls int,'//&
               &'StkCls int);'//CHAR(0)
       end if
       iRet = fsql3_exec(IoutDBref,SQLStmtStr)
       if (iRet .ne.0) then
          ISUMARY = 0
          return
       end if
    end if

    !     ASSIGN REAL VALUES TO DOUBLE PRECISION VARS

    FQMDB = FQMD
    FATQMDB = FATQMD
    YMAIB = YMAI

    if ((VARACD .eq. 'CS') .or. (VARACD .eq. 'LS') .or.&
         &(VARACD .eq. 'NE') .or. (VARACD .eq. 'SN') .or.&
         &(VARACD .eq. 'ON')) then

       !     KEEP THE EXISTING CREATE SCHEMA: TCuM/MCuM/CCuM ARE ON'S
       !     GTV/GMV/NMV IN THAT ORDER. ALSO ACCEPT AN EXISTING TABLE WITH
       !     THE FORMER INSERT'S MCuM/SCuM/NCuM NAMES, WITHOUT RENAMING OR
       !     REINTERPRETING ITS PREVIOUS ROWS (FOUND_BUGS.md 31).
       SQLStmtStr = 'SELECT TCuM,MCuM,CCuM,RTCuM,RMCuM,RCCuM '//&
            &'FROM FVS_Summary_East_Metric LIMIT 0;'//CHAR(0)
       iRet = fsql3_prepare(IoutDBref,SQLStmtStr)
       if (iRet.eq.0) then
          iRet = fsql3_finalize(IoutDBref)
          CVOLS = 'TCuM,MCuM,CCuM,'
          RVOLS = 'RTCuM,RMCuM,RCCuM,'
       else
          CVOLS = 'MCuM,SCuM,NCuM,'
          RVOLS = 'RMCuM,RSCuM,RNCuM,'
       end if

       write(SQLStmtStr,*)'INSERT INTO FVS_Summary_East_Metric',&
            &' (CaseID,StandID,',&
            &'Year,Age,Tph,BA,SDI,CCF,TopHt,QMD,',TRIM(CVOLS),&
            &'RTph,',TRIM(RVOLS),'ATBA,ATSDI,ATCCF,ATTopHt,',&
            &'ATQMD,PrdLen,Acc,Mort,MAI,ForTyp,SizeCls,StkCls)',&
            &'VALUES(''',CASEID,''',''',SQL_TEXT(NPLT),''',?,?,?,',&
            &'?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?);'
    else
       write(SQLStmtStr,*)'INSERT INTO FVS_Summary_Metric',&
            &' (CaseID,StandID,',&
            &'Year,Age,Tph,BA,SDI,CCF,TopHt,QMD,TCuM,MCuM,BdNA,',&
            &'RTph,RTCuM,RMCuM,RBdNA,ATBA,ATSDI,ATCCF,ATTopHt,',&
            &'ATQMD,PrdLen,Acc,Mort,MAI,ForTyp,SizeCls,StkCls)',&
            &'VALUES(''',CASEID,''',''',SQL_TEXT(NPLT),''',?,?,?,',&
            &'?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?);'
    end if
    iRet = fsql3_prepare(IoutDBref,trim(SQLStmtStr)//CHAR(0))
    if (iRet .ne.0) then
       ISUMARY = 0
       return
    end if

    ColNumber = 1
    call DBSSUMRYBIND(IoutDBref,ColNumber,iRet, &
         &IYEAR,IAGE,ITPA,IBA,ISDI,ICCF,ITOPHT,FQMDB)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,ITCUFT)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,IMCUFT)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,IBDFT)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,IRTPA)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,IRTCUFT)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,IRMCUFT)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,IRBDFT)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,IATBA)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,IATSDI)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,IATCCF)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,IATTOPHT)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_double(IoutDBref,ColNumber,FATQMDB)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,IPRDLEN)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,IACC)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,IMORT)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_double(IoutDBref,ColNumber,YMAIB)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,IFORTP)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,ISZCL)

    ColNumber = ColNumber+1
    iRet = fsql3_bind_int(IoutDBref,ColNumber,ISTCL)

    iRet = fsql3_step(IoutDBref)
    iRet = fsql3_finalize(IoutDBref)
    if (iRet.ne.0) then
       ISUMARY = 0
    end if
    return
  end subroutine DBSSUMRY_METRIC

  subroutine DBSSUMRY2_METRIC
    use DBSCASE_MOD, only: DBSCASE
    use OUTCOM_MOD, only: IOSUM, OACC, OBFCUR, OBFREM, OCVCUR, OCVREM, OMCCUR, OMCREM, OMORT, &
         &ONTREM, TRTPA, TRTCUFT, TRMCUFT, TRBDFT
    use SUMTAB_MOD, only: IBTAVH, IBTCCF, ISDI, ISDIAT, BCYMAI
    use DB_STATE_MOD, only: ISUMARY, IOUTDBREF, CASEID
    use METRIC_MOD, only: INTOCM, FTTOM, ACRTOHA, FT2PACRTOM2PHA, FT3PACRTOM3PHA
    use OPCOM_MOD, only: TSTV1
    use PLOT_MOD, only: NPLT, IFORTP, ISTCL, ISZCL, ATAVD, ATAVH, ATBA, ATCCF, ATTPA, GROSPC, &
         &OLDBA, OLDTPA, ORMSQD
    use CONTRL_MOD, only: VARACD, ICYC, NCYC, IY
    implicit none

    !     PURPOSE: TO POPULATE A DATABASE WITH SUMMARY STATISTICS

    ! Common blocks
    include 'PRGPRM.f90'

    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_ADDCOLIFABSENT
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_BIND_DOUBLE
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_BIND_INT
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_BIND_TEXT
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_CLOSE
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_COLCNT
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_COLDOUBLE
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_COLINT
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_COLISNULL
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_COLNAME
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_COLREAL
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_COLTEXT
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_COLTYPE
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_ERRMSG
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_EXEC
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_FINALIZE
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_OPEN
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_PREPARE
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_RESET
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_STEP
    !DEC$ ATTRIBUTES DLLIMPORT :: FSQL3_TABLEEXISTS
#if !(_WIN64)
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_ADDCOLIFABSENT' :: FSQL3_ADDCOLIFABSENT
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_BIND_DOUBLE'    :: FSQL3_BIND_DOUBLE
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_BIND_INT'       :: FSQL3_BIND_INT
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_BIND_TEXT'      :: FSQL3_BIND_TEXT
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_CLOSE'          :: FSQL3_CLOSE
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_COLCNT'         :: FSQL3_COLCNT
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_COLDOUBLE'      :: FSQL3_COLDOUBLE
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_COLINT'         :: FSQL3_COLINT
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_COLISNULL'      :: FSQL3_COLISNULL
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_COLNAME'        :: FSQL3_COLNAME
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_COLREAL'        :: FSQL3_COLREAL
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_COLTEXT'        :: FSQL3_COLTEXT
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_COLTYPE'        :: FSQL3_COLTYPE
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_ERRMSG'         :: FSQL3_ERRMSG
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_EXEC'           :: FSQL3_EXEC
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_FINALIZE'       :: FSQL3_FINALIZE
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_OPEN'           :: FSQL3_OPEN
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_PREPARE'        :: FSQL3_PREPARE
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_RESET'          :: FSQL3_RESET
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_STEP'           :: FSQL3_STEP
    !DEC$ ATTRIBUTES ALIAS:'_FSQL3_TABLEEXISTS'    :: FSQL3_TABLEEXISTS 
#endif

    ! Variables
    integer :: IYEAR,ICCF,ITOPHT,IOSDI,IPRDLEN,IHRVC,IAGEOUT
    double precision :: DPTPA,DPTPTPA,DPBA,DPQMD,DPTCUFT,DPTPTCUFT,DPMCUFT,DPTPMCUFT,DPBDFT,DPTPBDFT,&
         &DPACC,DPMORT,DPMAI,DPRTPA,DPRTCUFT,DPRMCUFT,DPRBDFT
    double precision :: DX
    integer :: ColNumber,iRet,I
    integer :: IX
    character(len=2000) :: SQLStmtStr
    character(len=24) :: TABLENAME

    integer :: fsql3_tableexists,fsql3_exec,fsql3_bind_int,fsql3_step,fsql3_prepare,fsql3_bind_double,&
         &fsql3_finalize

    if (ISUMARY.ne.2) return

    IYEAR = IY(ICYC)
    IAGEOUT = IOSUM(2,ICYC)
    ICCF = IBTCCF(ICYC)
    ITOPHT = IBTAVH(ICYC)
    IOSDI = ISDI(ICYC)
    DPTPA = OLDTPA/GROSPC
    DPBA = OLDBA/GROSPC
    DPQMD = ORMSQD
    IHRVC = 0
    if (ICYC.gt.NCYC) then
       DPTCUFT = OCVCUR(7)/GROSPC
       DPMCUFT = OMCCUR(7)/GROSPC
       DPBDFT = OBFCUR(7)/GROSPC
    else
       DPTCUFT = TSTV1(4)
       DPMCUFT = TSTV1(5)
       DPBDFT = TSTV1(6)
    end if
    DPTPTPA = DPTPA   + (TRTPA/GROSPC)
    DPTPTCUFT = DPTCUFT + (TRTCUFT/GROSPC)
    DPTPMCUFT = DPMCUFT + (TRMCUFT/GROSPC)
    DPTPBDFT = DPBDFT  + (TRBDFT/GROSPC)
    DPRTPA = 0.
    DPRTCUFT = 0.
    DPRMCUFT = 0.
    DPRBDFT = 0.
    IPRDLEN = 0
    DPACC = 0.
    IPRDLEN = IOSUM(14,ICYC)
    DPACC = OACC(7)/GROSPC
    DPMORT = OMORT(7)/GROSPC
    DPMAI = BCYMAI(ICYC)
    if (ICYC.le.NCYC) then
       DPRTPA = ONTREM(7)/GROSPC
       DPRTCUFT = OCVREM(7)/GROSPC
       DPRMCUFT = OMCREM(7)/GROSPC
       DPRBDFT = OBFREM(7)/GROSPC
       if (DPRTPA.le.0.) then
          IPRDLEN = IOSUM(14,ICYC)
          DPACC = OACC(7)/GROSPC
          DPMORT = OMORT(7)/GROSPC
          DPMAI = BCYMAI(ICYC)
       else
          IHRVC = 1
       end if
    end if

    call DBSCASE(1)

    !     DEFINE TABLENAME

    if ((VARACD .eq. 'CS') .or. (VARACD .eq. 'LS') .or.&
         &(VARACD .eq. 'NE') .or. (VARACD .eq. 'SN') .or.&
         &(VARACD .eq. 'ON')) then
       TABLENAME = 'FVS_Summary2_East_Metric'
    else
       TABLENAME = 'FVS_Summary2_Metric'
    end if
    iRet = fsql3_tableexists(IoutDBref,TRIM(TABLENAME)//CHAR(0))
    if (iRet.eq.0) then

       !       EASTERN VARIANT VOLUME NOMENCLATURE

       if ((VARACD .eq. 'CS') .or. (VARACD .eq. 'LS') .or.&
            &(VARACD .eq. 'NE') .or. (VARACD .eq. 'SN') .or.&
            &(VARACD .eq. 'ON')) then

          SQLStmtStr = 'CREATE TABLE '//TRIM(TABLENAME)//&
               &' (CaseID text not null,'//&
               &'StandID text not null,'//&
               &'Year int,'//&
               &'RmvCode int,'//&
               &'Age int,'//&
               &'Tph real,'//&
               &'TPrdTph real,'//&
               &'BA real,'//&
               &'SDI int,'//&
               &'CCF int,'//&
               &'TopHt int,'//&
               &'QMD real,'//&
               &'MCuM real,'//&
               &'TPrdMCuM real,'//&
               &'SCuM real,'//&
               &'TPrdSCuM real,'//&
               &'NCuM real,'//&
               &'TPrdNCuM real,'//&
               &'RTph real,'//&
               &'RMCuM real,'//&
               &'RSCuM real,'//&
               &'RNCuM real,'//&
               &'PrdLen int,'//&
               &'Acc real,'//&
               &'Mort real,'//&
               &'MAI real,'//&
               &'ForTyp int,'//&
               &'SizeCls int,'//&
               &'StkCls int);'//CHAR(0)
       else

          !       WESTERN VARIANT VOLUME NOMENCLATURE

          SQLStmtStr = 'CREATE TABLE '//TRIM(TABLENAME)//&
               &' (CaseID text not null,'//&
               &'StandID text not null,'//&
               &'Year int,'//&
               &'RmvCode int,'//&
               &'Age int,'//&
               &'Tph real,'//&
               &'TPrdTph real,'//&
               &'BA real,'//&
               &'SDI int,'//&
               &'CCF int,'//&
               &'TopHt int,'//&
               &'QMD real,'//&
               &'TCuM real,'//&
               &'TPrdTCuM real,'//&
               &'MCuM real,'//&
               &'TPrdMCuM real,'//&
               &'NABdM real,'//&
               &'TPrdNABdM real,'//&
               &'RTph real,'//&
               &'RTCuM real,'//&
               &'RMCuM real,'//&
               &'RNABdM real,'//&
               &'PrdLen int,'//&
               &'Acc real,'//&
               &'Mort real,'//&
               &'MAI real,'//&
               &'ForTyp int,'//&
               &'SizeCls int,'//&
               &'StkCls int);'//CHAR(0)
       end if
       iRet = fsql3_exec(IoutDBref,SQLStmtStr)
       if (iRet .ne.0) then
          ISUMARY = 0
          return
       end if
    end if
    do I = 1,2
       if (IHRVC.eq.1) then
          DPTPTPA = DPTPTPA   - DPRTPA
          DPTPTCUFT = DPTPTCUFT - DPRTCUFT
          DPTPMCUFT = DPTPMCUFT - DPRMCUFT
          DPTPBDFT = DPTPBDFT  - DPRBDFT
       end if
       if ((VARACD .eq. 'CS') .or. (VARACD .eq. 'LS') .or.&
            &(VARACD .eq. 'NE') .or. (VARACD .eq. 'SN') .or.&
            &(VARACD .eq. 'ON')) then

          SQLStmtStr = 'INSERT INTO '//TRIM(TABLENAME)//&
               &' (CaseID,StandID,Year,RmvCode,Age,Tph,TPrdTph,BA,SDI,'//&
               &'CCF,TopHt,QMD,MCuM,TPrdMCuM,SCuM,TPrdSCuM,NCuM,'//&
               &'TPrdNCuM,RTph,RMCuM,RSCuM,RNCuM,'//&
               &'PrdLen,Acc,Mort,MAI,ForTyp,SizeCls,StkCls'//&
               &")VALUES('"//CASEID//"','"//SQL_TEXT(NPLT)//"',?,?,?,?,?,"//&
               &'?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?);'&
               &//CHAR(0)
       else
          SQLStmtStr = 'INSERT INTO '//TRIM(TABLENAME)//&
               &' (CaseID,StandID,Year,RmvCode,Age,Tph,TPrdTph,BA,SDI,'//&
               &'CCF,TopHt,QMD,TCuM,TPrdTCuM,MCuM,TPrdMCuM,NABdM,'//&
               &'TPrdNABdM,RTph,RTCuM,RMCuM,RNABdM,'//&
               &'PrdLen,Acc,Mort,MAI,ForTyp,SizeCls,StkCls'//&
               &")VALUES('"//CASEID//"','"//SQL_TEXT(NPLT)//"',?,?,?,?,?,"//&
               &'?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?,?);'&
               &//CHAR(0)
       end if
       iRet = fsql3_prepare(IoutDBref,SQLStmtStr)
       if (iRet .ne.0) then
          ISUMARY = 0
          return
       end if
       ColNumber = 1
       iRet = fsql3_bind_int(IoutDBref,ColNumber,IYEAR)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_int(IoutDBref,ColNumber,IHRVC)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_int(IoutDBref,ColNumber,IAGEOUT)

       ColNumber = ColNumber+1
       DX = DPTPA/ACRtoHA
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DX)

       ColNumber = ColNumber+1
       DX = DPTPTPA/ACRtoHA
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DX)

       ColNumber = ColNumber+1
       DX = DPBA*FT2pACRtoM2pHA
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DX)

       ColNumber = ColNumber+1
       IX = NINT(IOSDI/ACRtoHA)
       iRet = fsql3_bind_int(IoutDBref,ColNumber,IX)

       ColNumber = ColNumber+1
       iRet = fsql3_bind_int(IoutDBref,ColNumber,ICCF)

       ColNumber = ColNumber+1
       IX = NINT(ITOPHT*FTtoM)
       iRet = fsql3_bind_int(IoutDBref,ColNumber,IX)

       ColNumber = ColNumber+1
       DX = DPQMD*INtoCM
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DX)

       ColNumber = ColNumber+1
       DX = DPTCUFT*FT3pACRtoM3pHA
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DX)

       ColNumber = ColNumber+1
       DX = DPTPTCUFT*FT3pACRtoM3pHA
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DX)

       ColNumber = ColNumber+1
       DX = DPMCUFT*FT3pACRtoM3pHA
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DX)

       ColNumber = ColNumber+1
       DX = DPTPMCUFT*FT3pACRtoM3pHA
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DX)

       ColNumber = ColNumber+1
       DX = DPBDFT*0.0
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DX)

       ColNumber = ColNumber+1
       DX = DPTPBDFT*0.0
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DX)

       ColNumber = ColNumber+1
       DX = DPRTPA/ACRtoHA
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DX)

       ColNumber = ColNumber+1
       DX = DPRTCUFT*FT3pACRtoM3pHA
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DX)

       ColNumber = ColNumber+1
       DX = DPRMCUFT*FT3pACRtoM3pHA
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DX)

       ColNumber = ColNumber+1
       DX = DPRBDFT*0.0
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DX)

       ColNumber = ColNumber+1
       iRet = fsql3_bind_int(IoutDBref,ColNumber,IPRDLEN)

       ColNumber = ColNumber+1
       DX = DPACC*FT3pACRtoM3pHA
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DX)

       ColNumber = ColNumber+1
       DX = DPMORT*FT3pACRtoM3pHA
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DX)

       ColNumber = ColNumber+1
       DX = DPMAI*FT3pACRtoM3pHA
       iRet = fsql3_bind_double(IoutDBref,ColNumber,DX)

       ColNumber = ColNumber+1
       iRet = fsql3_bind_int(IoutDBref,ColNumber,IFORTP)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_int(IoutDBref,ColNumber,ISZCL)
       ColNumber = ColNumber+1
       iRet = fsql3_bind_int(IoutDBref,ColNumber,ISTCL)
       iRet = fsql3_step(IoutDBref)
       iRet = fsql3_finalize(IoutDBref)
       if (IHRVC.eq.0) exit
       IHRVC = 2
       IOSDI = ISDIAT(ICYC)
       ICCF = NINT(ATCCF/GROSPC)
       ITOPHT = NINT(ATAVH)
       DPQMD = ATAVD
       DPBA = ATBA/GROSPC
       DPTPA = ATTPA/GROSPC
       DPTCUFT = MAX(0.,DPTCUFT-DPRTCUFT)
       DPMCUFT = MAX(0.,DPMCUFT-DPRMCUFT)
       DPBDFT = MAX(0.,DPBDFT -DPRBDFT)
       DPRTPA = 0.
       DPRTCUFT = 0.
       DPRMCUFT = 0.
       DPRBDFT = 0.
    end do

    if (iRet.ne.0) then
       ISUMARY = 0
    end if
    return
  end subroutine DBSSUMRY2_METRIC

end module DBSSUMRY_METRIC_MOD
