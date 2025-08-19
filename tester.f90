program main
    use nc_reader
    use fourier1

    implicit none
    type(nc_data) :: nc
    real(8) :: dt, p0, t0, bu, bv, babs   ! dt, pi, theta
    real(8) :: pout, tout, rout, zout
    integer :: s_ind, steps, istep
    integer :: unit_out

    real(8) :: ku, kv, p1, t1

    call read_nc("wout_iota0_42.nc", nc)

    ! 값 설정
    s_ind = 120
    dt    = 5.0d-6   ! 시간 간격 (예시)
    p0    = 0.0d0
    t0    = 2.0d0   
    steps = 2000000

    ! 출력 파일 열기

    rout = compc(p0, t0, nc%xm_nyq, nc%xn_nyq, nc%rmnc(:,s_ind))
    zout = comps(p0, t0, nc%xm_nyq, nc%xn_nyq, nc%zmns(:,s_ind))
    print*, rout, zout, sin(3.14159)
end program main
