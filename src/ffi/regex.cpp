/*
 * Copyright (c) 2011, Andrew Sorensen
 *
 * All rights reserved.
 *
 *
 * Redistribution and use in source and binary forms, with or without
 * modification, are permitted provided that the following conditions are met:
 *
 * 1. Redistributions of source code must retain the above copyright notice,
 *    this list of conditions and the following disclaimer.
 *
 * 2. Redistributions in binary form must reproduce the above copyright notice,
 *    this list of conditions and the following disclaimer in the documentation
 *    and/or other materials provided with the distribution.
 *
 * Neither the name of the authors nor other contributors may be used to endorse
 * or promote products derived from this software without specific prior written
 * permission.
 *
 *
 * THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS"
 * AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
 * IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE
 * ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT OWNER OR CONTRIBUTORS BE
 * LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR
 * CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF
 * SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS
 * INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN
 * CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE)
 * ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
 * POSSIBILITY OF SUCH DAMAGE.
 *
 */

#include "SchemeFFIRegistry.h"

#include "EXTRegex.h"

#include <algorithm>
#include <ranges>
#include <string>
#include <string_view>
#include <vector>

namespace extemp::ffi {

using regex::matchDataFor;

namespace {

// A pattern pcre2 rejects is a Scheme error carrying pcre2's message and the
// offset it stopped at, so a typo in a compiler regex is loud instead of
// quietly matching nothing.
regex::PatternPtr cachedPattern(const char* Pattern, pointer Args) {
    auto re = regex::compile(Pattern);
    if (!re) {
        throw ScmRuntimeError(std::string(ffi_current_name()) + ": invalid regex \"" + Pattern +
                                  "\" at offset " + std::to_string(re.error().offset) + ": " +
                                  re.error().message,
                              Args);
    }
    return *re;
}

pointer makeString(scheme* Scheme, std::string_view Text) {
    return mk_counted_string(Scheme, Text.data(), int(Text.size()));
}

pointer makeStrings(scheme* Scheme, const std::vector<std::string_view>& Texts) {
    return makeList(Scheme, Texts, [&](std::string_view t) { return makeString(Scheme, t); });
}

int regexExec(const regex::PatternPtr& Re, const regex::MatchDataPtr& MatchData,
              std::string_view Data) {
    return regex::search(Re, MatchData, Data);
}

pointer regex_match(scheme* Scheme, pointer Args) {
    const std::string_view data(argString(Scheme, Args, 1));
    const auto re(cachedPattern(argString(Scheme, Args, 2), Args));
    const auto matchData(matchDataFor(re));
    return (regexExec(re, matchData, data) > 0) ? Scheme->T : Scheme->F;
}

pointer regex_matched(scheme* Scheme, pointer Args) {
    const std::string_view data(argString(Scheme, Args, 1));
    const auto re(cachedPattern(argString(Scheme, Args, 2), Args));
    const auto matchData(matchDataFor(re));
    const int groups = std::max(regexExec(re, matchData, data), 0);
    const PCRE2_SIZE* ovector = pcre2_get_ovector_pointer(matchData.get());
    return makeList(Scheme, std::views::iota(0, groups), [&](int i) {
        const PCRE2_SIZE start = ovector[2 * size_t(i)];
        const PCRE2_SIZE end = ovector[2 * size_t(i) + 1];
        return makeString(Scheme, start == PCRE2_UNSET ? "" : data.substr(start, end - start));
    });
}

pointer regex_match_all(scheme* Scheme, pointer Args) {
    std::string_view data(argString(Scheme, Args, 1));
    const auto re(cachedPattern(argString(Scheme, Args, 2), Args));
    const auto matchData(matchDataFor(re));
    std::vector<std::string_view> found;
    while (!data.empty() && regexExec(re, matchData, data) > 0) {
        const PCRE2_SIZE* ovector = pcre2_get_ovector_pointer(matchData.get());
        found.push_back(data.substr(ovector[0], ovector[1] - ovector[0]));
        // a zero-width match leaves the end offset where the search started,
        // so step at least one character or this never terminates
        data.remove_prefix(std::max<size_t>(ovector[1], 1));
    }
    return makeStrings(Scheme, found);
}

pointer regex_split(scheme* Scheme, pointer Args) {
    std::string_view data(argString(Scheme, Args, 1));
    const auto re(cachedPattern(argString(Scheme, Args, 2), Args));
    const auto matchData(matchDataFor(re));
    std::vector<std::string_view> pieces;
    while (!data.empty()) {
        if (regexExec(re, matchData, data) < 1) {
            pieces.push_back(data);  // what is left after the last match
            break;
        }
        const PCRE2_SIZE* ovector = pcre2_get_ovector_pointer(matchData.get());
        // a zero-width match at the start of what's left: take one character
        // into this piece, so the loop makes progress
        const bool stuck = ovector[1] == 0;
        pieces.push_back(data.substr(0, stuck ? 1 : ovector[0]));
        data.remove_prefix(stuck ? 1 : ovector[1]);
    }
    return makeStrings(Scheme, pieces);
}

pointer regex_replace(scheme* Scheme, pointer Args) {
    const std::string_view data(argString(Scheme, Args, 1));
    const auto re(cachedPattern(argString(Scheme, Args, 2), Args));
    const std::string result = regex::replaceFirst(re, data, argString(Scheme, Args, 3));
    return mk_counted_string(Scheme, result.data(), int(result.size()));
}

}  // namespace

std::span<const FFIEntry> regexDefs() {
    static const FFIEntry defs[] = {
        FFI_DEF("regex:match?", regex_match, 2, 0, false),
        FFI_DEF("regex:matched", regex_matched, 2, 0, false),
        FFI_DEF("regex:match-all", regex_match_all, 2, 0, false),
        FFI_DEF("regex:split", regex_split, 2, 0, false),
        FFI_DEF("regex:replace", regex_replace, 3, 0, false),
    };
    return defs;
}

}  // namespace extemp::ffi
