module fourier1
    implicit none
contains
    function compc(theta,phi,xm,xn,coeff) result(output)
        integer, intent(in) :: xm(:), xn(:)
        real(8), intent(in) :: theta, phi
        real(8), intent(in) :: coeff(:)
        real(8) :: output
        integer :: istep
        integer :: xm_l

        xm_l = size(xm)
        output = 0.0d0
        do istep = 1, xm_l
            output = output + coeff(istep) * cos(xm(istep)*theta - xn(istep)*phi*0.5)
        end do
    end function compc
    function comps(theta2,phi2,xm2,xn2,coeff2) result(output2)
        integer, intent(in) :: xm2(:), xn2(:)
        real(8), intent(in) :: theta2, phi2
        real(8), intent(in) :: coeff2(:)
        real(8) :: output2
        integer :: istep2
        integer :: xm_l2

        xm_l2 = size(xm2)
        output2 = 0.0d0
        do istep2 = 1, xm_l2
            output2 = output2 + coeff2(istep2) * sin(xm2(istep2)*theta2 - xn2(istep2)*phi2*0.5)
        end do
    end function comps
end module fourier1