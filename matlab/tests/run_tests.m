function run_tests()
%run_tests  Run the unit tests in GNU Octave or MATLAB.
%
%   From the matlab/ directory:
%     octave-cli --no-gui --eval "addpath(pwd); addpath(fullfile(pwd, 'tests')); run_tests"
%     matlab -batch "addpath(pwd); addpath(fullfile(pwd, 'tests')); run_tests"
%
%   Runs every tests/test_*.m file.  Each returns an N-by-2 cell of
%   {name, function handle}.  Raises an error (non-zero exit status) when a
%   test fails.
    here = fileparts(mfilename('fullpath'));
    files = dir(fullfile(here, 'test_*.m'));
    failures = {};
    total = 0;
    for i = 1:numel(files)
        [~, suite] = fileparts(files(i).name);
        tests = feval(suite);
        for j = 1:size(tests, 1)
            total = total + 1;
            label = sprintf('%s/%s', suite, tests{j, 1});
            try
                tests{j, 2}();
                fprintf('PASS %s\n', label);
            catch me
                failures{end+1} = label; %#ok<AGROW>
                fprintf('FAIL %s\n     %s\n', label, me.message);
            end
        end
    end
    fprintf('\n%d tests, %d failed\n', total, numel(failures));
    if ~isempty(failures)
        error('copilot:testsFailed', '%d of %d tests failed: %s', numel(failures), ...
            total, strjoin(failures, ', '));
    end
end
