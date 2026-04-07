function [f, fp, w, uj, F] = rhombus_to_disk_function()


    % Rhombus vertices and we take it counterclockwise
    w = [ 1, 1i/sqrt(3), -1, -1i/sqrt(3) ].';
    p = polygon(w);

    % Forward SC map of unit disk to rhombus
    F = diskmap(p);

    % Inverse map of rhombus to unit disk
    f = @(z) evalinv(F, z);

    % Derivative of inverse map using reciprocal rule
    fp = @(z) 1 ./ evaldiff(F, evalinv(F, z));

    % Corner images in disk
    uj = f(w);
end
