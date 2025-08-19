module rk4
    
    implicit none
    use fourier1
contains

    ! 4th-order Runge-Kutta integrator for a system of ODEs: dy/dt = f(t, y)
    subroutine rk4_step(f, t, y, dt, yout)
        interface
            subroutine f(t, y, dydt)
                real, intent(in) :: t
                real, intent(in) :: y(:)
                real, intent(out) :: dydt(:)
            end subroutine f
        end interface
        real, intent(in) :: t, y(:), dt
        real, intent(out) :: yout(:)
        real :: k1(size(y)), k2(size(y)), k3(size(y)), k4(size(y)), yt(size(y))
        integer :: n

        call f(t, y, k1)
        yt = y + 0.5*dt*k1
        call f(t + 0.5*dt, yt, k2)
        yt = y + 0.5*dt*k2
        call f(t + 0.5*dt, yt, k3)
        yt = y + dt*k3
        call f(t + dt, yt, k4)

        yout = y + dt*(k1 + 2.0*k2 + 2.0*k3 + k4)/6.0
    end subroutine rk4_step

end module rk4