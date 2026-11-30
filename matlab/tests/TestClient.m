classdef TestClient < matlab.unittest.TestCase
    % TestClient  matlab.unittest entry point for the MATLAB SDK unit tests.
    %
    %   Run from the matlab/ directory:
    %     results = runtests('tests/TestClient.m');
    %     disp(results);
    %
    %   The tests live in tests/test_*.m and run in MATLAB and GNU Octave
    %   (see tests/run_tests.m); this class runs the same suite.

    methods (Test)
        function portableSuite(testCase)
            %portableSuite  Every tests/test_*.m case passes.
            here = fileparts(mfilename('fullpath'));
            addpath(fileparts(here));
            addpath(here);
            failure = '';
            try
                run_tests();
            catch me
                failure = me.message;
            end
            testCase.verifyEmpty(failure, failure);
        end
    end
end
