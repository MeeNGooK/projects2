PROGRAM net1
    use netcdf
    implicit none
    integer :: ncid, status
    
    !!!!!!!!여기서부터는 varid(integer, ) value(딱 맞게)로 계속 선언해주기!!!!!!

    ! 1 ns
    integer :: nsid
    integer    :: nsv
    
    ! 2 xm
    integer :: xmid
    integer, allocatable :: xmv(:)

    ! 3 xn
    integer :: xnid
    real, allocatable :: xnv(:)

    ! 4 xm_nyq
    integer :: xm_nyqid
    real, allocatable :: xm_nyqv(:)

    ! 5 xn_nyq
    integer :: xn_nyqid
    real, allocatable :: xn_nyqv(:)

    ! 6 rmnc
    integer :: rmncid
    real, allocatable :: rmncv(:,:)

    ! 7 zmns
    integer :: zmnsid
    real, allocatable :: zmnsv(:,:)

    ! 8 mnmax, mnmax_nyq
    integer :: mnmaxid, mnmax_nyqid
    integer :: mnmaxv, mnmax_nyqv

    ! 9 bsupvmnc
    integer :: bsupvmncid
    real, allocatable :: bsupvmncv(:,:)

    ! 10 bsupumnc
    integer :: bsupumncid
    real, allocatable :: bsupumncv(:,:)



    status = nf90_open("wout_iota0_42.nc", nf90_nowrite, ncid)
    ! 파일 오픈   file open

    ! ns get
    status = nf90_inq_varid(ncid, "ns", nsid)
    status = nf90_get_var(ncid, nsid, nsv)

    ! mnmax get

    status = nf90_inq_varid(ncid, "mnmax", mnmaxid)
    status = nf90_get_var(ncid, mnmaxid, mnmaxv)

    ! allocate xm, xn

    allocate(xmv(mnmaxv))
    allocate(xnv(mnmaxv))
    ! mnmax_nyq get

    status = nf90_inq_varid(ncid,"mnmax_nyq", mnmax_nyqid)
    status = nf90_get_var(ncid, mnmax_nyqid, mnmax_nyqv)

    ! allocate xm_nyq, xn_nyq

    allocate(xm_nyqv(mnmax_nyqv))
    allocate(xn_nyqv(mnmax_nyqv))

    ! xn_nyq get
    status = nf90_inq_varid(ncid, "xn_nyq", xn_nyqid)
    status = nf90_get_var(ncid, xn_nyqid, xn_nyqv)

    ! xm get
    status = nf90_inq_varid(ncid, "xm", xmid)
    status = nf90_get_var(ncid, xmid, xmv)

    ! xm_nyq get
    status = nf90_inq_varid(ncid, "xm_nyq", xm_nyqid)
    status = nf90_get_var(ncid, xm_nyqid, xm_nyqv)

    allocate(bsupumncv(nsv, mnmax_nyqv))
    allocate(bsupvmncv(nsv, mnmax_nyqv))

    ! bsupumnc get
    status = nf90_inq_varid(ncid, "bsupumnc", bsupumncid)
    status = nf90_get_var(ncid, bsupumncid, bsupumncv)

    ! bsupvmnc get
    status = nf90_inq_varid(ncid, "bsupvmnc", bsupvmncid)
    status = nf90_get_var(ncid, bsupvmncid, bsupvmncv)

    

    status = nf90_close(ncid)

    print *, "nsv = ", nsv
    print *, "mnmaxv = ", mnmaxv
    print *, "xmv = ", xmv
    print *, "bsupumncv = ", bsupumncv(0, 3)
    print *, "bsupvmncv = ", bsupvmncv(0, 3)
END PROGRAM