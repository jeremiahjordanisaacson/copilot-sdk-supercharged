function assert_equal(actual, expected, label)
%assert_equal  Fail with both values shown unless ACTUAL equals EXPECTED.
    if nargin < 3
        label = 'value';
    end
    if ~isequal(actual, expected)
        error('test:notEqual', '%s: expected %s, got %s', label, ...
            describe(expected), describe(actual));
    end
end

function text = describe(value)
    try
        text = jsonencode(value);
    catch
        text = sprintf('<%s>', class(value));
    end
end
