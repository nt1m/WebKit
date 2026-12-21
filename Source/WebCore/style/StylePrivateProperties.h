/*
 * Copyright (C) 2026 Apple Inc. All rights reserved.
 *
 * Redistribution and use in source and binary forms, with or without
 * modification, are permitted provided that the following conditions
 * are met:
 * 1. Redistributions of source code must retain the above copyright
 *    notice, this list of conditions and the following disclaimer.
 * 2. Redistributions in binary form must reproduce the above copyright
 *    notice, this list of conditions and the following disclaimer in the
 *    documentation and/or other materials provided with the distribution.
 *
 * THIS SOFTWARE IS PROVIDED BY APPLE INC. AND ITS CONTRIBUTORS ``AS IS''
 * AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO,
 * THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR
 * PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL APPLE INC. OR ITS CONTRIBUTORS
 * BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR
 * CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF
 * SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS
 * INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN
 * CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE)
 * ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF
 * THE POSSIBILITY OF SUCH DAMAGE.
 */

#pragma once

#include "ContainerQuery.h"
#include "StyleRule.h"
#include <wtf/HashMap.h>
#include <wtf/HashSet.h>
#include <wtf/text/AtomStringHash.h>

namespace WebCore {

class CSSVariableData;
class StyleProperties;

namespace Style {

// A private property is a custom property with a hidden name, which only the rules where it is visible refer to.
// https://drafts.csswg.org/css-mixins/#private

struct PrivatePropertyNames {
    // "When a style rule contains any @private rules (including those nested in nested group rules), the set of custom
    // properties they contain define the style rule's private property names."
    HashSet<AtomString> names;
    // Identifies the private properties of the style rule in their hidden names.
    std::optional<PrivateScopeIdentifier> firstPrivateRuleIdentifier;
};
PrivatePropertyNames privatePropertyNames(const Vector<Ref<StyleRuleBase>>&);

// A name that only the style system makes. The key identifies the style rule or the mixin application that has the private
// property, so the same rules always give the same names.
AtomString makeHiddenPrivatePropertyName(StringView privateScopeKey, const AtomString& name);

struct HiddenPrivatePropertyName {
    StringView privateScopeKey;
    StringView name;
};
std::optional<HiddenPrivatePropertyName> parseHiddenPrivatePropertyName(StringView);

// For Web Inspector, the keys of the private scopes of the private properties that declarations with hidden names declare, by name.
HashMap<AtomString, WTF::String> privateScopeKeys(const StyleProperties& propertiesWithHiddenNames);

// The private property names visible in a rule, mapped to their hidden names.
using HiddenPrivatePropertyNames = HashMap<AtomString, AtomString>;

// The values with the declarations and the references of private properties renamed to their hidden names, or null if
// they have none.
RefPtr<StyleProperties> renamePrivateProperties(const StyleProperties&, const HiddenPrivatePropertyNames&);
RefPtr<CSSVariableData> renamePrivatePropertyReferences(const CSSVariableData&, const HiddenPrivatePropertyNames&);
std::optional<CQ::ContainerQuery> renamePrivatePropertyReferences(const CQ::ContainerQuery&, const HiddenPrivatePropertyNames&);

} // namespace Style
} // namespace WebCore
