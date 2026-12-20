// Copyright 2015 The Chromium Authors. All rights reserved.
// Copyright (C) 2016 Apple Inc. All rights reserved.
//
// Redistribution and use in source and binary forms, with or without
// modification, are permitted provided that the following conditions are
// met:
//
//    * Redistributions of source code must retain the above copyright
// notice, this list of conditions and the following disclaimer.
//    * Redistributions in binary form must reproduce the above
// copyright notice, this list of conditions and the following disclaimer
// in the documentation and/or other materials provided with the
// distribution.
//    * Neither the name of Google Inc. nor the names of its
// contributors may be used to endorse or promote products derived from
// this software without specific prior written permission.
//
// THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
// "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
// LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR
// A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT
// OWNER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL,
// SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT
// LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE,
// DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY
// THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT
// (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
// OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.

#pragma once

#include "CSSParserTokenRange.h"
#include "CSSValueKeywords.h"
#include <WebCore/CSSNamespacePrefixMap.h>
#include <wtf/RefPtr.h>
#include <wtf/Vector.h>
#include <wtf/text/AtomString.h>

namespace WebCore {

class CSSCustomPropertyValue;
struct CSSParserContext;

namespace Style {
class CustomProperty;
}

class CSSSubstitutionParser {
public:
    static bool containsSubstitutionFunctions(CSSParserTokenRange, const CSSParserContext&);

    // The arbitrary substitution function that the token starts, if it is one.
    static std::optional<CSSValueID> substitutionFunction(const CSSParserToken&, const CSSParserContext&);

    // <if-args-branch> = <declaration-value> : <declaration-value>?
    // The first top-level colon of a branch of if() separates its condition from its value.
    struct IfArgumentsBranch {
        CSSParserTokenRange condition;
        std::optional<CSSParserTokenRange> value;
    };
    static IfArgumentsBranch consumeIfArgumentsBranch(CSSParserTokenRange&);

    static RefPtr<CSSCustomPropertyValue> parseDeclarationValue(const AtomString&, CSSParserTokenRange, const CSSParserContext&, const CSSNamespacePrefixMap& = { });
    static RefPtr<const Style::CustomProperty> parseInitialValueForUniversalSyntax(const AtomString&, CSSParserTokenRange);

    NODELETE static bool isValidCustomPropertyName(const CSSParserToken&);
    NODELETE static bool startsWithReservedNamedArgument(CSSParserTokenRange);

    // The arguments of a <dashed-function>, trimmed and with the braces of {}-wrapped ones removed.
    enum class AllowEmptyArguments : bool { No, Yes };
    static std::optional<Vector<CSSParserTokenRange>> consumeDashedFunctionArguments(CSSParserTokenRange, const CSSParserContext&, AllowEmptyArguments);
    // Consumes the <integer [0,∞]>* indices of an env() reference. Returns std::nullopt if one is invalid.
    static std::optional<Vector<unsigned, 2>> consumeEnvVariableIndices(CSSParserTokenRange&);
};

} // namespace WebCore
