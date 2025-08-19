program main
    use nc_reader
    use fourier1

    implicit none
    type(nc_data) :: nc
    real(8) :: dt, p0, t0, bu, bv, babs   ! dt, pi, theta
    real(8) :: pout, tout, rout, zout
    integer :: s_ind, steps, istep
    integer :: unit_out
    real(8) :: d1
    real(8) :: ku, kv, p1, t1

    call read_nc("wout_iota0_42.nc", nc)

    ! 값 설정
    s_ind = 100
    dt    = 5.0d-6   ! 시간 간격 (예시)
    p0    = 0.0d0
    t0    = 2.0d0   
    steps = 2000000
    d1=2.0d0
    ! 출력 파일 열기
    unit_out = 10
    open(unit=unit_out, file="dat.dat", status="replace", action="write", form="formatted")

    ! 헤더 작성
    write(unit_out,*) "dt=", dt
    write(unit_out,*) "s_ind=", s_ind
    write(unit_out,*) "steps=", steps
    write(unit_out,*)
    write(unit_out,'(A)') "istep          p0              t0              rout            zout"

    ! 시뮬레이션 및 데이터 기록
    do istep=1, steps
        ! rk4 갱신 파트
        bu = compc(p0, t0, nc%xm_nyq, nc%xn_nyq, nc%bsupumnc(:,s_ind))
        bv = compc(p0, t0, nc%xm_nyq, nc%xn_nyq, nc%bsupvmnc(:,s_ind))
        babs=compc(p0, t0, nc%xm_nyq, nc%xn_nyq, nc%bmnc(:,s_ind))

        ku = dt*bu/babs
        kv = dt*bv/babs
        t1=t0+ku/6
        p1=p0+kv/6

        bu = compc(p0+kv/2, t0+ku/2, nc%xm_nyq, nc%xn_nyq, nc%bsupumnc(:,s_ind))
        bv = compc(p0+kv/2, t0+ku/2, nc%xm_nyq, nc%xn_nyq, nc%bsupvmnc(:,s_ind))
        babs=compc(p0+kv/2, t0+ku/2, nc%xm_nyq, nc%xn_nyq, nc%bmnc(:,s_ind))

        ku = dt*bu/babs
        kv = dt*bv/babs
        t1=t1+ku/3
        p1=p1+kv/3

        bu = compc(p0+kv/2, t0+ku/2, nc%xm_nyq, nc%xn_nyq, nc%bsupumnc(:,s_ind))
        bv = compc(p0+kv/2, t0+ku/2, nc%xm_nyq, nc%xn_nyq, nc%bsupvmnc(:,s_ind))
        babs=compc(p0+kv/2, t0+ku/2, nc%xm_nyq, nc%xn_nyq, nc%bmnc(:,s_ind))    

        ku = dt*bu/babs
        kv = dt*bv/babs
        t1=t1+ku/3
        p1=p1+kv/3

        bu = compc(p0+kv, t0+ku, nc%xm_nyq, nc%xn_nyq, nc%bsupumnc(:,s_ind))
        bv = compc(p0+kv, t0+ku, nc%xm_nyq, nc%xn_nyq, nc%bsupvmnc(:,s_ind))
        babs=compc(p0+kv, t0+ku, nc%xm_nyq, nc%xn_nyq, nc%bmnc(:,s_ind))  

        ku = dt*bu/babs
        kv = dt*bv/babs
        t1=t1+ku/6
        p1=p1+kv/6

        p0=p1
        t0=t1
        !rk4 갱신 끝

        rout = compc(p0, t0, nc%xm, nc%xn, nc%rmnc(:,s_ind))
        zout = comps(p0, t0, nc%xm, nc%xn, nc%zmns(:,s_ind))

        ! 데이터 기록
        if (mod(istep, 1000) == 0) then
            write(unit_out, '(I8,2X,4E16.8)') istep, p0, t0, rout, zout
        end if

    end do

    close(unit_out)

end program main
