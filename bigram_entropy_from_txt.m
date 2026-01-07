function bigram_entropy_from_txt(filename)
    % Reads a .txt file (one region per line) and calculates bigram entropy for each sequence
    % Example usage: bigram_entropy_from_txt('polyxy_regions.txt')
    fid = fopen(filename, 'r');
    assert(fid > 0, 'Could not open file: %s', filename);
    H2_all = [];
    line_count = 0;
    disp('Seq # | Length |     H2    | Sequence');
    disp('-----------------------------------------------');
    while ~feof(fid)
        raw_line = fgetl(fid);
        % Extract only capital letter sequences (ignore numbers, category, dash, etc)
        if ischar(raw_line)
            tokens = regexp(raw_line, '([A-Z]+)', 'tokens');
            if isempty(tokens), continue; end
            seq = tokens{1}{1};
            if length(seq) < 4, continue; end % need at least 4 letters for bigrams
            H2 = ngram_entropy(seq, 2);
            H2_all(end+1) = H2;
            line_count = line_count + 1;
            fprintf('%4d  |  %5d | %8.4f | %s\n', line_count, length(seq), H2, seq);
        end
    end
    fclose(fid);
    % Show mean ± std
    if ~isempty(H2_all)
        mu = mean(H2_all);
        sigma = std(H2_all);
        figure,histogram(H2_all);
        fprintf('\nMean H_2 (bigram entropy): %.4f ± %.4f bits (n=%d)\n', mu, sigma, length(H2_all));
    else
        disp('No valid sequences found.');
    end
end

function H = ngram_entropy(chain, n)
    N = length(chain);
    grams = strings(N - n + 1, 1);
    for i = 1:N - n + 1
        grams(i) = chain(i:i + n - 1);
    end
    [uGrams, ~, idx] = unique(grams);
    counts = accumarray(idx, 1);
    probs = counts / sum(counts);
    H = -sum(probs .* log2(probs));
end
