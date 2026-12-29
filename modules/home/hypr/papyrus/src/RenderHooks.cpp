#include "PapyrusLayout.hpp"

#include <algorithm>
#include <cmath>
#include <format>
#include <limits>

namespace __attribute__((visibility("hidden"))) Papyrus {

    namespace {
        using OrigRenderWorkspaceWindowsFn = void (*)(Render::IHyprRenderer*, Render::CRenderContext&, PHLMONITOR, PHLWORKSPACE, const Time::steady_tp&, Render::eSceneMode);
        using OrigShouldRenderWindowFn     = bool (*)(Render::IHyprRenderer*, PHLWINDOW, PHLMONITOR, PHLWORKSPACE, Render::eSceneMode);
        using OrigSendWindowSizeFn         = void (*)(Layout::CWindowTarget*, bool);

        constexpr double             kMinScale     = 0.08;
        constexpr double             kMaxScale     = 1.0;
        constexpr double             kScaleEpsilon = 0.0008;
        constexpr double             kTransEpsilon = 0.35;
        constexpr double             kCardGap      = 18.0;
        constexpr double             kCardHeaderH  = 28.0;
        constexpr double             kCardInnerPad = 10.0;

        bool isWindowInWorkspace(const PHLWINDOW& w, const PHLWORKSPACE& ws) {
            if (!w || !ws || !w->mapped() || w->isHidden())
                return false;
            if (w->presentation().onSpecialWorkspace())
                return false;
            return w->presentation().workspace() == ws;
        }

        SP<Render::ITexture> getCachedTextTexture(const std::string& text, const CHyprColor& color, int fontPt, const std::string& fontFamily, int weight = 700,
                                                  int maxWidth = 0) {
            if (text.empty())
                return nullptr;
            const auto key = std::format("{}|{:08x}|{}|{}|{}|{}", fontPt, color.getAsHex(), weight, maxWidth, fontFamily, text);
            if (auto it = g_state.textCache.find(key); it != g_state.textCache.end())
                return it->second;

            if (g_state.textCache.size() > 256)
                g_state.textCache.clear();

            auto tex = Render::renderer()->renderText(text, color, fontPt, false, fontFamily, maxWidth, weight);
            if (!tex && !fontFamily.empty())
                tex = Render::renderer()->renderText(text, color, fontPt, false, "", maxWidth, weight);
            if (tex)
                g_state.textCache.emplace(key, tex);
            return tex;
        }

        std::vector<std::string> generateJumpLabels(size_t count) {
            std::string keys = g_state.cfg.jumpKeys ? g_state.cfg.jumpKeys->value() : std::string("asdfghjklqwertyuiopzxcvbnm");
            std::string alphabet;
            for (unsigned char ch : keys) {
                char low = sc<char>(std::tolower(ch));
                if (low >= 'a' && low <= 'z' && alphabet.find(low) == std::string::npos)
                    alphabet.push_back(low);
            }
            if (alphabet.empty())
                alphabet = "asdfghjklqwertyuiopzxcvbnm";

            std::vector<std::string> labels;
            labels.reserve(count);
            if (count == 0)
                return labels;

            const size_t base = alphabet.size();
            if (count <= base) {
                for (size_t i = 0; i < count; ++i)
                    labels.emplace_back(1, alphabet[i]);
                return labels;
            }
            for (size_t i = 0; i < base && labels.size() < count; ++i) {
                for (size_t j = 0; j < base && labels.size() < count; ++j) {
                    std::string code;
                    code.push_back(alphabet[i]);
                    code.push_back(alphabet[j]);
                    labels.push_back(std::move(code));
                }
            }
            return labels;
        }

        void drawRoundedRectPx(Render::CRenderContext& ctx, const CBox& boxPx, const CHyprColor& color, float roundPx) {
            if (boxPx.width <= 0.5 || boxPx.height <= 0.5)
                return;
            CRectPassElement::SRectData data;
            data.box   = boxPx;
            data.color = color;
            data.round = Math::SCornerRadii(roundPx);
            Render::IHyprRenderer::currentPass(ctx).add(makeUnique<CRectPassElement>(data));
        }

        void drawBorderFramePx(Render::CRenderContext& ctx, const CBox& boxPx, const CHyprColor& color, double thicknessPx) {
            const double t = std::max(1.0, thicknessPx);
            drawRoundedRectPx(ctx, {boxPx.x, boxPx.y, boxPx.width, t}, color, 0.0f);
            drawRoundedRectPx(ctx, {boxPx.x, boxPx.y + boxPx.height - t, boxPx.width, t}, color, 0.0f);
            drawRoundedRectPx(ctx, {boxPx.x, boxPx.y, t, boxPx.height}, color, 0.0f);
            drawRoundedRectPx(ctx, {boxPx.x + boxPx.width - t, boxPx.y, t, boxPx.height}, color, 0.0f);
        }

        void drawTexturePx(Render::CRenderContext& ctx, const SP<Render::ITexture>& tex, const CBox& boxPx, float alpha = 1.0f) {
            if (!tex || tex->m_size.x <= 0 || tex->m_size.y <= 0)
                return;
            CTexPassElement::SRenderData data;
            data.tex = tex;
            data.box = boxPx;
            data.a   = alpha;
            Render::IHyprRenderer::currentPass(ctx).add(makeUnique<CTexPassElement>(data));
        }

        CHyprColor cfgColor(const SP<Config::Values::CColorValue>& val, CHyprColor fallback) {
            return val ? CHyprColor(sc<uint64_t>(val->value())) : fallback;
        }

        // Renders hy3-style Stylix tab bars using native Hyprland pass elements (CRectPassElement + CBorderPassElement + optional CTexPassElement).
        // Queued directly BEFORE workspace windows inside normal, overview, and grid FBO passes so floating/pinned windows render cleanly on top.
        void renderWorkspaceTabBars(Render::CRenderContext& ctx, const PHLMONITOR& mon, const PHLWORKSPACE& ws, bool applyWsAnim) {
            if (!mon || !ws)
                return;
            if (Fullscreen::controller()->getPresentedFullscreenWindow(ws))
                return;

            auto* algo = findAlgoForWorkspace(ws);
            if (!algo || algo->tabBars().empty())
                return;

            const double   monScale   = std::max(0.5, sc<double>(mon->m_scale));
            const float    cfgOpacity = g_state.cfg.tabsOpacity ? std::clamp(g_state.cfg.tabsOpacity->value(), 0.0f, 1.0f) : 1.0f;
            const float    wsAlpha    = (applyWsAnim && ws->m_alpha) ? std::clamp(ws->m_alpha->value(), 0.0f, 1.0f) : 1.0f;
            const float    opacityMul = cfgOpacity * wsAlpha;
            if (opacityMul <= 0.01f)
                return;
            const Vector2D wsAnimOff  = (applyWsAnim && ws->m_renderOffset) ? ws->m_renderOffset->value() : Vector2D{0.0, 0.0};

            const double      radiusPx   = std::max(0.0, sc<double>(g_state.cfg.tabsRadius ? g_state.cfg.tabsRadius->value() : 6L)) * monScale;
            const double      bdPx       = std::max(0.0, sc<double>(g_state.cfg.tabsBorderWidth ? g_state.cfg.tabsBorderWidth->value() : 2L)) * monScale;
            const bool        renderText = g_state.cfg.tabsRenderText ? g_state.cfg.tabsRenderText->value() : false;
            const bool        textCenter = g_state.cfg.tabsTextCenter ? g_state.cfg.tabsTextCenter->value() : true;
            const std::string fontFam    = g_state.cfg.tabsTextFont ? g_state.cfg.tabsTextFont->value() : std::string("Sans");
            const int         fontPt     = std::max(8, sc<int>(std::round(sc<double>(g_state.cfg.tabsTextHeight ? g_state.cfg.tabsTextHeight->value() : 8L) * monScale)));
            const double      textPadPx  = std::max(0.0, sc<double>(g_state.cfg.tabsTextPadding ? g_state.cfg.tabsTextPadding->value() : 3L)) * monScale;

            const auto wsMon      = ws->m_monitor.lock() ? ws->m_monitor.lock() : mon;
            const bool monFocused = (Desktop::focusState()->monitor() == wsMon);
            const bool wsActive   = (wsMon && wsMon->m_activeWorkspace == ws);
            auto&      pass       = Render::IHyprRenderer::currentPass(ctx);

            // Build O(1) stableID -> window map once per call instead of O(T * W) scans.
            std::unordered_map<uint64_t, PHLWINDOW> winById;
            for (const auto& w : Desktop::windowState()->windows()) {
                if (w && w->mapped() && (w->m_workspace == ws || w->presentation().workspace() == ws))
                    winById.emplace(w->metadata().stableID(), w);
            }

            const CHyprColor cAct    = cfgColor(g_state.cfg.tabsColActive, CHyprColor(0.54f, 0.68f, 0.96f, 0.33f));
            const CHyprColor cActBd  = cfgColor(g_state.cfg.tabsColActiveBorder, CHyprColor(0.54f, 0.68f, 0.96f, 0.93f));
            const CHyprColor cActTxt = cfgColor(g_state.cfg.tabsColActiveText, CHyprColor(0.80f, 0.83f, 0.96f, 1.0f));
            const CHyprColor cAlt    = cfgColor(g_state.cfg.tabsColActiveAltMon, CHyprColor(0.38f, 0.38f, 0.38f, 0.25f));
            const CHyprColor cAltBd  = cfgColor(g_state.cfg.tabsColActiveAltMonBorder, CHyprColor(0.50f, 0.50f, 0.50f, 0.93f));
            const CHyprColor cAltTxt = cfgColor(g_state.cfg.tabsColActiveAltMonText, CHyprColor(0.80f, 0.83f, 0.96f, 1.0f));
            const CHyprColor cFoc    = cfgColor(g_state.cfg.tabsColFocused, CHyprColor(0.29f, 0.30f, 0.39f, 0.38f));
            const CHyprColor cFocBd  = cfgColor(g_state.cfg.tabsColFocusedBorder, CHyprColor(0.43f, 0.45f, 0.55f, 0.80f));
            const CHyprColor cFocTxt = cfgColor(g_state.cfg.tabsColFocusedText, CHyprColor(0.72f, 0.75f, 0.88f, 1.0f));
            const CHyprColor cIna    = cfgColor(g_state.cfg.tabsColInactive, CHyprColor(0.21f, 0.23f, 0.31f, 0.25f));
            const CHyprColor cInaBd  = cfgColor(g_state.cfg.tabsColInactiveBorder, CHyprColor(0.36f, 0.38f, 0.47f, 0.67f));
            const CHyprColor cInaTxt = cfgColor(g_state.cfg.tabsColInactiveText, CHyprColor(0.65f, 0.68f, 0.80f, 1.0f));
            const CHyprColor cUrg    = cfgColor(g_state.cfg.tabsColUrgent, CHyprColor(0.93f, 0.53f, 0.59f, 0.40f));
            const CHyprColor cUrgBd  = cfgColor(g_state.cfg.tabsColUrgentBorder, CHyprColor(0.93f, 0.53f, 0.59f, 0.93f));
            const CHyprColor cUrgTxt = cfgColor(g_state.cfg.tabsColUrgentText, CHyprColor(1.0f, 1.0f, 1.0f, 1.0f));
            const CHyprColor cLck    = cfgColor(g_state.cfg.tabsColLocked, CHyprColor(0.93f, 0.83f, 0.62f, 0.33f));
            const CHyprColor cLckBd  = cfgColor(g_state.cfg.tabsColLockedBorder, CHyprColor(0.93f, 0.83f, 0.62f, 0.93f));
            const CHyprColor cLckTxt = cfgColor(g_state.cfg.tabsColLockedText, CHyprColor(0.80f, 0.83f, 0.96f, 1.0f));

            for (const auto& bar : algo->tabBars()) {
                for (const auto& seg : bar.segments) {
                    if (seg.rect.w <= 1.0 || seg.rect.h <= 1.0)
                        continue;

                    bool urgent = false;
                    for (uint64_t wid : seg.subtreeWindowIds) {
                        if (auto it = winById.find(wid); it != winById.end() && (it->second->m_hints & Desktop::View::WINDOW_HINT_URGENT)) {
                            urgent = true;
                            break;
                        }
                    }

                    CHyprColor fillCol   = cIna;
                    CHyprColor borderCol = cInaBd;
                    CHyprColor textCol   = cInaTxt;

                    if (urgent) {
                        fillCol   = cUrg;
                        borderCol = cUrgBd;
                        textCol   = cUrgTxt;
                    } else if (bar.locked && seg.active) {
                        fillCol   = cLck;
                        borderCol = cLckBd;
                        textCol   = cLckTxt;
                    } else if (seg.active && bar.containerFocused && wsActive) {
                        fillCol   = monFocused ? cAct : cAlt;
                        borderCol = monFocused ? cActBd : cAltBd;
                        textCol   = monFocused ? cActTxt : cAltTxt;
                    } else if (seg.active) {
                        fillCol   = cFoc;
                        borderCol = cFocBd;
                        textCol   = cFocTxt;
                    }

                    const double sx        = (seg.rect.x - mon->m_position.x + wsAnimOff.x) * monScale;
                    const double sy        = (seg.rect.y - mon->m_position.y + wsAnimOff.y) * monScale;
                    const double sw        = seg.rect.w * monScale;
                    const double sh        = seg.rect.h * monScale;
                    const double clampedBd = std::min(bdPx, std::min(sw, sh) * 0.35);
                    const CBox   innerPx   = {sx + clampedBd, sy + clampedBd, std::max(1.0, sw - 2.0 * clampedBd), std::max(1.0, sh - 2.0 * clampedBd)};
                    const float  outerR    = sc<float>(std::min(radiusPx, std::min(sw, sh) * 0.5));
                    const float  innerR    = sc<float>(std::max(0.0, sc<double>(outerR) - clampedBd * 0.5));

                    drawRoundedRectPx(ctx, innerPx, fillCol.modifyA(fillCol.a * opacityMul), innerR);

                    if (clampedBd >= 0.5) {
                        CBorderPassElement::SBorderData bdata;
                        bdata.box           = innerPx;
                        bdata.grad1         = Config::CGradientValueData(borderCol);
                        bdata.a             = opacityMul;
                        bdata.round         = Math::SCornerRadii(innerR);
                        bdata.outerRound    = Math::SCornerRadii(outerR);
                        bdata.borderSize    = std::max(1, sc<int>(std::round(clampedBd)));
                        bdata.roundingPower = 2.0f;
                        pass.add(makeUnique<CBorderPassElement>(bdata));
                    }

                    if (renderText) {
                        std::string label;
                        if (auto it = winById.find(seg.windowId); it != winById.end())
                            label = it->second->metadata().title();
                        if (label.empty() && seg.isGroup)
                            label = (seg.childLayout == eGroupLayout::Tabbed) ? "[Tab]" : (seg.childLayout == eGroupLayout::SplitV ? "[V]" : "[H]");
                        const int maxTextW = sc<int>(std::floor(std::max(0.0, innerPx.width - 2.0 * textPadPx)));
                        if (!label.empty() && maxTextW >= 8) {
                            auto tex = getCachedTextTexture(label, textCol, fontPt, fontFam, 600, maxTextW);
                            if (tex && tex->m_size.x > 0 && tex->m_size.y > 0) {
                                const double drawW = std::min(sc<double>(tex->m_size.x), std::max(1.0, innerPx.width - 2.0 * textPadPx));
                                const double drawH = std::min(sc<double>(tex->m_size.y), innerPx.height);
                                const double tx    = textCenter ? (innerPx.x + (innerPx.width - drawW) * 0.5) : (innerPx.x + textPadPx);
                                const double ty    = innerPx.y + (innerPx.height - drawH) * 0.5;
                                drawTexturePx(ctx, tex, {tx, ty, drawW, drawH}, opacityMul);
                            }
                        }
                    }
                }
            }
        }

        // Visual indicators: insertion-direction edge bar, selection highlight, and trailmark corner dot.
        void renderVisualIndicators(Render::CRenderContext& ctx, const PHLMONITOR& mon) {
            if (!mon || (g_state.cfg.showIndicators && !g_state.cfg.showIndicators->value()))
                return;
            if (g_state.grid.active && g_state.grid.monitorId == mon->m_id)
                return;
            if (mon->m_activeSpecialWorkspace)
                return;

            const auto ws = mon->m_activeWorkspace;
            if (!ws || ws->type() == Workspace::eWorkspaceType::SPECIAL)
                return;
            if (Fullscreen::controller()->getPresentedFullscreenModes(ws).internal == Fullscreen::FSMODE_FULLSCREEN)
                return;

            const double   monScale = std::max(0.5, sc<double>(mon->m_scale));
            double         wsScale  = 1.0;
            Vector2D       wsTrans  = {0.0, 0.0};
            bool           zoomed   = false;
            if (auto it = g_state.workspaces.find(wsPtr(ws)); it != g_state.workspaces.end()) {
                wsScale = sc<double>(it->second.curScale);
                wsTrans = it->second.curTranslate;
                zoomed  = (it->second.curScale < 0.999f || std::abs(wsTrans.x) > 0.5 || std::abs(wsTrans.y) > 0.5);
            }
            const Vector2D wsAnimOff = (!zoomed && ws->m_renderOffset) ? ws->m_renderOffset->value() : Vector2D{0.0, 0.0};
            const float    wsAlpha   = (!zoomed && ws->m_alpha) ? std::clamp(ws->m_alpha->value(), 0.0f, 1.0f) : 1.0f;
            if (wsAlpha <= 0.05f)
                return;

            auto projectBoxPx = [&](const PHLWINDOW& w) -> CBox {
                const Vector2D pos = (w->position(Desktop::View::IGeometric::GEOMETRIC_CURRENT) - mon->m_position + wsAnimOff) * wsScale + wsTrans;
                const Vector2D sz  = w->size(Desktop::View::IGeometric::GEOMETRIC_CURRENT) * wsScale;
                return {pos.x * monScale, pos.y * monScale, sz.x * monScale, sz.y * monScale};
            };

            const CHyprColor indCol = g_state.cfg.indicatorColor ? CHyprColor(sc<uint64_t>(g_state.cfg.indicatorColor->value())) : CHyprColor(0.54f, 0.68f, 0.96f, 0.92f);
            const CHyprColor selCol = g_state.cfg.selectionColor ? CHyprColor(sc<uint64_t>(g_state.cfg.selectionColor->value())) : CHyprColor(0.78f, 0.58f, 0.96f, 0.95f);
            const CHyprColor mrkCol = g_state.cfg.trailmarkColor ? CHyprColor(sc<uint64_t>(g_state.cfg.trailmarkColor->value())) : CHyprColor(0.65f, 0.85f, 0.58f, 0.95f);

            // 1. Insertion-direction edge bar (scrolling mode) & raised-group highlight frame (both scrolling and papyrus-tree).
            if (auto* algo = findAlgoForWorkspace(ws)) {
                if (!algo->model().isTreeMode()) {
                    const auto activeW = Desktop::focusState()->window();
                    if (activeW && !activeW->isFloating() && isWindowInWorkspace(activeW, ws)) {
                        const float winAlpha = std::clamp(activeW->presentation().alphaTotal(), 0.0f, 1.0f) * wsAlpha;
                        if (winAlpha > 0.05f) {
                            const CBox   b          = projectBoxPx(activeW);
                            const double thickness  = std::max(2.5, 4.0 * monScale * std::max(0.5, wsScale));
                            const double inset      = std::min(b.width, b.height) * 0.18;
                            const auto&  m          = algo->model();
                            const bool   vertical   = m.transposed ? !m.mode.insertVertical : m.mode.insertVertical;
                            const bool   beforeEdge = (m.mode.insertPos == eInsertPos::Before || m.mode.insertPos == eInsertPos::Beg);

                            CBox bar;
                            if (vertical) {
                                const double barW = std::max(12.0, b.width - 2.0 * inset);
                                const double y    = beforeEdge ? (b.y + 2.0) : (b.y + b.height - thickness - 2.0);
                                bar               = {b.x + (b.width - barW) * 0.5, y, barW, thickness};
                            } else {
                                const double barH = std::max(12.0, b.height - 2.0 * inset);
                                const double x    = beforeEdge ? (b.x + 2.0) : (b.x + b.width - thickness - 2.0);
                                bar               = {x, b.y + (b.height - barH) * 0.5, thickness, barH};
                            }
                            drawRoundedRectPx(ctx, bar, indCol.modifyA(indCol.a * winAlpha), sc<float>(thickness * 0.5));
                        }
                    }
                }

                if (const auto& raisedRect = algo->raisedNodeRect(); raisedRect.has_value()) {
                    const Vector2D pos = (Vector2D{raisedRect->x, raisedRect->y} - mon->m_position + wsAnimOff) * wsScale + wsTrans;
                    const Vector2D sz  = Vector2D{raisedRect->w, raisedRect->h} * wsScale;
                    const CBox     rb  = {pos.x * monScale, pos.y * monScale, sz.x * monScale, sz.y * monScale};
                    drawBorderFramePx(ctx, rb, selCol.modifyA(0.95f * wsAlpha), std::max(2.5, 4.0 * monScale));
                }
            }

            // 2. Selection border frame & 3. Trailmark corner badge across visible windows on workspace.
            const bool hasSelection = !g_state.selection.empty();
            const bool hasTrail     = !g_state.trails.empty() && g_state.activeTrail < g_state.trails.size() && !g_state.trails[g_state.activeTrail].empty();
            if (!hasSelection && !hasTrail)
                return;

            const CBox monBoundsPx = {0.0, 0.0, mon->m_transformedSize.x, mon->m_transformedSize.y};
            for (const auto& w : Desktop::windowState()->windows()) {
                if (!isWindowInWorkspace(w, ws))
                    continue;
                const uint64_t sid = w->metadata().stableID();
                const bool     sel = hasSelection && g_state.selection.contains(sid);
                const bool     mrk = hasTrail && isWindowInActiveTrail(sid);
                if (!sel && !mrk)
                    continue;

                const float winAlpha = std::clamp(w->presentation().alphaTotal(), 0.0f, 1.0f) * wsAlpha;
                if (winAlpha <= 0.05f)
                    continue;

                const CBox b = projectBoxPx(w);
                if (b.x + b.width < monBoundsPx.x || b.x > monBoundsPx.width || b.y + b.height < monBoundsPx.y || b.y > monBoundsPx.height)
                    continue;

                if (sel)
                    drawBorderFramePx(ctx, b, selCol.modifyA(selCol.a * winAlpha), std::max(2.0, 3.5 * monScale));

                if (mrk) {
                    const double dot = std::max(6.0, 10.0 * monScale * std::max(0.55, wsScale));
                    const double pad = std::max(4.0, 8.0 * monScale * std::max(0.55, wsScale));
                    drawRoundedRectPx(ctx, {b.x + b.width - dot - pad, b.y + pad, dot, dot}, mrkCol.modifyA(mrkCol.a * winAlpha), sc<float>(dot * 0.5));
                }
            }
        }

        void renderJumpBadges(Render::CRenderContext& ctx, const PHLMONITOR& mon) {
            if (!g_state.jump.active || !mon || g_state.jump.monitorId != mon->m_id)
                return;

            updateJumpTargetPositions(mon);
            if (g_state.jump.targets.empty())
                return;

            const double      monScale = std::max(0.5, sc<double>(mon->m_scale));
            const CHyprColor  bgCol    = g_state.cfg.jumpBgColor ? CHyprColor(sc<uint64_t>(g_state.cfg.jumpBgColor->value())) : CHyprColor(0.08f, 0.09f, 0.13f, 0.94f);
            const CHyprColor  fgCol    = g_state.cfg.jumpFgColor ? CHyprColor(sc<uint64_t>(g_state.cfg.jumpFgColor->value())) : CHyprColor(0.95f, 0.96f, 0.98f, 1.0f);
            const CHyprColor  bdCol    = g_state.cfg.jumpBorderColor ? CHyprColor(sc<uint64_t>(g_state.cfg.jumpBorderColor->value())) : CHyprColor(0.45f, 0.72f, 0.98f, 1.0f);
            const std::string fontFam  = g_state.cfg.jumpFont ? g_state.cfg.jumpFont->value() : std::string("Sans");

            const int    fontPt = std::max(14, sc<int>(std::round(22.0 * monScale)));
            const double padX   = 14.0 * monScale;
            const double padY   = 8.0 * monScale;
            const double bdPx   = 2.0 * monScale;

            for (const auto& t : g_state.jump.targets) {
                const bool  matchesPrefix = g_state.jump.typedPrefix.empty() || t.label.starts_with(g_state.jump.typedPrefix);
                const float alpha         = matchesPrefix ? 1.0f : 0.22f;

                std::string upper = t.label;
                std::transform(upper.begin(), upper.end(), upper.begin(), [](unsigned char c) { return sc<char>(std::toupper(c)); });

                auto tex = getCachedTextTexture(upper, fgCol, fontPt, fontFam, 800, 0);
                if (!tex)
                    continue;

                const double pillW = std::max(40.0 * monScale, tex->m_size.x + 2.0 * padX);
                const double pillH = std::max(34.0 * monScale, tex->m_size.y + 2.0 * padY);
                const double cx    = t.screenCenterLogical.x * monScale;
                const double cy    = t.screenCenterLogical.y * monScale;

                const CBox outerBox = {cx - pillW * 0.5 - bdPx, cy - pillH * 0.5 - bdPx, pillW + 2.0 * bdPx, pillH + 2.0 * bdPx};
                const CBox innerBox = {cx - pillW * 0.5, cy - pillH * 0.5, pillW, pillH};
                const CBox textBox  = {cx - tex->m_size.x * 0.5, cy - tex->m_size.y * 0.5, tex->m_size.x, tex->m_size.y};

                drawRoundedRectPx(ctx, outerBox, bdCol.modifyA(bdCol.a * alpha), sc<float>(10.0 * monScale));
                drawRoundedRectPx(ctx, innerBox, bgCol.modifyA(bgCol.a * alpha), sc<float>(8.0 * monScale));
                drawTexturePx(ctx, tex, textBox, alpha);
            }
        }

        void sanitizeTransformedSubPass(Render::CRenderPass& subPass) {
            // Drop shadows use unscaled range and call disableScissor(); pre-blur and backdrop scopes are unused while snapshot-rendering scaled previews.
            subPass.removeAllOfType("CShadowPassElement");
            subPass.removeAllOfType("CPreBlurElement");
            subPass.removeAllOfType("CBackdropScopePassElement");
        }

        // Custom EK_CUSTOM pass element for Mode B (Single-Workspace 2D Overview / scale_workspace).
        // Executes the recorded workspace sub-pass with renderingTransformedSource = true so Hyprland
        // does not intersect off-screen window boxes with 1.0x monitor damage before applying renderModif.
        class CPapyrusOverviewPassElement : public IPassElement {
          public:
            CPapyrusOverviewPassElement(UP<Render::CRenderPass>&& subPass, Render::SRenderModifData modif) :
                m_subPass(std::move(subPass)), m_modif(std::move(modif)) {}

            std::vector<UP<IPassElement>> draw(Render::CRenderContext& ctx) override {
                const auto mon = ctx.m_data.pMonitor.lock();
                if (!m_subPass || !mon)
                    return {};

                const CRegion fullDamage{0.0, 0.0, std::ceil(mon->m_transformedSize.x), std::ceil(mon->m_transformedSize.y)};
                const auto    dataGuard = ctx.saveDrawState();

                ctx.m_data.surface.reset();
                ctx.m_data.clipBox                    = {};
                ctx.m_data.damage                     = fullDamage;
                ctx.m_data.finalDamage                = fullDamage;
                ctx.m_data.renderModif                = m_modif;
                ctx.m_data.noSimplify                 = true;
                ctx.m_data.renderingTransformedSource = true;

                m_subPass->render(ctx, fullDamage);
                return {};
            }

            bool needsLiveBlur(Render::CRenderContext&) override {
                return false;
            }
            bool needsPrecomputeBlur(Render::CRenderContext&) override {
                return false;
            }
            const char* passName() override {
                return "CPapyrusOverviewPassElement";
            }
            ePassElementType type() override {
                return EK_CUSTOM;
            }
            bool undiscardable(Render::CRenderContext&) override {
                return true;
            }
            bool disableSimplification(Render::CRenderContext&) override {
                return true;
            }
            bool requiresFullDamage(Render::CRenderContext&) override {
                return true;
            }

          private:
            UP<Render::CRenderPass>  m_subPass;
            Render::SRenderModifData m_modif;
        };

        // Custom EK_CUSTOM pass element for Mode A (Multi-Workspace Grid).
        // Renders each workspace card into a reused card-sized offscreen FBO when dirty, and blits
        // cached FBO textures directly during hover/idle frames for smooth 4K/HiDPI responsiveness.
        class CPapyrusGridTilePassElement : public IPassElement {
          public:
            CPapyrusGridTilePassElement(size_t tileIndex, UP<Render::CRenderPass>&& subPass, CBox drawContentBoxPx, CBox sourceContentBoxPx, int fbW, int fbH, float tileScale,
                                        Vector2D tileTranslatePx, float roundPx, float alpha) :
                m_tileIndex(tileIndex), m_subPass(std::move(subPass)), m_drawContentBoxPx(drawContentBoxPx), m_sourceContentBoxPx(sourceContentBoxPx), m_fbW(fbW), m_fbH(fbH),
                m_tileScale(tileScale), m_tileTranslatePx(tileTranslatePx), m_roundPx(roundPx), m_alpha(alpha) {}

            std::vector<UP<IPassElement>> draw(Render::CRenderContext& ctx) override {
                const auto mon = ctx.m_data.pMonitor.lock();
                if (!mon)
                    return {};

                const int fbW = std::max(2, m_fbW);
                const int fbH = std::max(2, m_fbH);

                if (g_state.gridTileFBs.size() <= m_tileIndex)
                    g_state.gridTileFBs.resize(m_tileIndex + 1);

                auto& fb = g_state.gridTileFBs[m_tileIndex];
                if (m_subPass) {
                    if (!fb)
                        fb = Render::renderer()->createFB(std::format("papyrus grid tile {}", m_tileIndex));

                    const DRMFormat fmt = mon->useFP16() ? DRM_FORMAT_ABGR16161616F : DRM_FORMAT_ARGB8888;
                    if (!fb || !fb->isAllocated() || sc<int>(fb->m_size.x) != fbW || sc<int>(fb->m_size.y) != fbH || fb->m_drmFormat != fmt) {
                        if (!fb || !fb->alloc(fbW, fbH, fmt))
                            return {};
                    }
                    fb->setImageDescription(mon->workBufferImageDescription());

                    const CRegion tileDamage{0.0, 0.0, sc<double>(fbW), sc<double>(fbH)};
                    {
                        const auto dataGuard = ctx.saveDrawState();
                        const auto fbGuard   = Render::renderer()->bindTempFB(ctx, fb);

                        ctx.m_data.surface.reset();
                        ctx.m_data.clipBox         = {};
                        ctx.m_data.damage          = tileDamage;
                        ctx.m_data.finalDamage     = tileDamage;
                        ctx.m_data.transformDamage = false;
                        ctx.m_data.fbSize          = fb->m_size;
                        Render::renderer()->setProjectionType(ctx, Render::RPT_EXPORT);

                        Render::renderer()->draw(ctx, CClearPassElement::SClearData{CHyprColor(0.0f, 0.0f, 0.0f, 0.0f)}, tileDamage);

                        Render::SRenderModifData modif;
                        modif.modifs.emplace_back(Render::SRenderModifData::RMOD_TYPE_SCALE, m_tileScale);
                        modif.modifs.emplace_back(Render::SRenderModifData::RMOD_TYPE_TRANSLATE, m_tileTranslatePx - m_sourceContentBoxPx.pos());

                        ctx.m_data.renderModif                = std::move(modif);
                        ctx.m_data.noSimplify                 = true;
                        ctx.m_data.renderingTransformedSource = true;

                        m_subPass->render(ctx, tileDamage);
                    }
                }

                if (!fb || !fb->isAllocated())
                    return {};

                auto tex = fb->getTexture();
                if (!tex || !tex->ok())
                    return {};

                CTexPassElement::SRenderData texData;
                texData.tex               = tex;
                texData.box               = m_drawContentBoxPx;
                texData.a                 = std::clamp(m_alpha, 0.0f, 1.0f);
                texData.round             = Math::SCornerRadii(m_roundPx);
                texData.damage            = ctx.m_data.damage.copy().intersect(m_drawContentBoxPx);
                texData.useProvidedDamage = true;

                if (!texData.damage.empty())
                    Render::renderer()->draw(ctx, texData, texData.damage);
                return {};
            }

            bool needsLiveBlur(Render::CRenderContext&) override {
                return false;
            }
            bool needsPrecomputeBlur(Render::CRenderContext&) override {
                return false;
            }
            const char* passName() override {
                return "CPapyrusGridTilePassElement";
            }
            ePassElementType type() override {
                return EK_CUSTOM;
            }
            bool undiscardable(Render::CRenderContext&) override {
                return true;
            }
            bool disableSimplification(Render::CRenderContext&) override {
                return true;
            }
            bool requiresFullDamage(Render::CRenderContext&) override {
                return true;
            }

          private:
            size_t                  m_tileIndex = 0;
            UP<Render::CRenderPass> m_subPass;
            CBox                    m_drawContentBoxPx;
            CBox                    m_sourceContentBoxPx;
            int                     m_fbW       = 2;
            int                     m_fbH       = 2;
            float                   m_tileScale = 1.0f;
            Vector2D                m_tileTranslatePx;
            float                   m_roundPx = 8.0f;
            float                   m_alpha   = 1.0f;
        };

        CBox scaleBoxFromCenter(const CBox& b, const Vector2D& ctr, double s) {
            if (std::abs(s - 1.0) <= 1e-4)
                return b;
            return {
                ctr.x + (b.x - ctr.x) * s,
                ctr.y + (b.y - ctr.y) * s,
                b.width * s,
                b.height * s,
            };
        }

        bool compositorAnimationsEnabled() {
            static auto PANIMENABLED = CConfigValue<Config::INTEGER>("animations:enabled");
            return !PANIMENABLED.good() || (*PANIMENABLED != 0);
        }

        void renderGridOverlay(Render::IHyprRenderer* thisptr, Render::CRenderContext& ctx, PHLMONITOR pMonitor, const Time::steady_tp& time) {
            auto origNormal = g_state.hkRenderWorkspaceWindows ? rc<OrigRenderWorkspaceWindowsFn>(g_state.hkRenderWorkspaceWindows->m_original) : nullptr;
            auto origFs     = g_state.hkRenderWorkspaceWindowsFullscreen ? rc<OrigRenderWorkspaceWindowsFn>(g_state.hkRenderWorkspaceWindowsFullscreen->m_original) : nullptr;
            if (!origNormal)
                return;

            if (g_state.grid.layoutDirty || g_state.grid.tiles.empty()) {
                rebuildWorkspaceGrid(pMonitor);
                g_state.grid.layoutDirty = false;
            }

            const double      monScale   = std::max(0.5, sc<double>(pMonitor->m_scale));
            const double      gridScale  = std::clamp(sc<double>(g_state.grid.curScale), 0.5, 1.0);
            const float       gridAlpha  = std::clamp(g_state.grid.curAlpha, 0.0f, 1.0f);
            const Vector2D    monCtrPx   = {pMonitor->m_transformedSize.x * 0.5, pMonitor->m_transformedSize.y * 0.5};
            const DRMFormat   fmt        = pMonitor->useFP16() ? DRM_FORMAT_ABGR16161616F : DRM_FORMAT_ARGB8888;
            const auto        now        = std::chrono::steady_clock::now();
            const CHyprColor  cardBg     = g_state.cfg.jumpBgColor ? CHyprColor(sc<uint64_t>(g_state.cfg.jumpBgColor->value())).modifyA(0.76f * gridAlpha) : CHyprColor(0.08f, 0.09f, 0.13f, 0.76f * gridAlpha);
            const CHyprColor  cardBd     = g_state.cfg.jumpBorderColor ? CHyprColor(sc<uint64_t>(g_state.cfg.jumpBorderColor->value())) : CHyprColor(0.45f, 0.72f, 0.98f, 0.90f);
            const CHyprColor  titleFg    = g_state.cfg.jumpFgColor ? CHyprColor(sc<uint64_t>(g_state.cfg.jumpFgColor->value())) : CHyprColor(0.95f, 0.96f, 0.98f, 0.95f);
            const std::string fontFam    = g_state.cfg.jumpFont ? g_state.cfg.jumpFont->value() : std::string("Sans");
            const int         titlePt    = std::max(10, sc<int>(std::round(13.0 * monScale)));
            const double      bdPx       = 2.0 * monScale;

            auto& pass = Render::IHyprRenderer::currentPass(ctx);

            // Release & shrink unused tile FBOs if workspace count dropped.
            if (g_state.gridTileFBs.size() > g_state.grid.tiles.size()) {
                for (size_t k = g_state.grid.tiles.size(); k < g_state.gridTileFBs.size(); ++k) {
                    if (g_state.gridTileFBs[k])
                        g_state.gridTileFBs[k]->release();
                }
                g_state.gridTileFBs.resize(g_state.grid.tiles.size());
            }

            for (size_t i = 0; i < g_state.grid.tiles.size(); ++i) {
                auto& tile = g_state.grid.tiles[i];
                auto  ws   = tile.workspace.lock();
                if (!ws)
                    continue;

                const bool isActive  = (ws == pMonitor->m_activeWorkspace);
                const bool isHovered = (sc<int>(i) == g_state.grid.hoveredTile);

                const CBox cardPxRaw = {tile.cardBox.x * monScale, tile.cardBox.y * monScale, tile.cardBox.width * monScale, tile.cardBox.height * monScale};
                const CBox cardPx    = scaleBoxFromCenter(cardPxRaw, monCtrPx, gridScale);
                const CBox outPx     = {cardPx.x - bdPx, cardPx.y - bdPx, cardPx.width + 2.0 * bdPx, cardPx.height + 2.0 * bdPx};
                const CBox srcContentPx = {
                    std::floor(tile.contentBox.x * monScale),
                    std::floor(tile.contentBox.y * monScale),
                    std::max(2.0, std::ceil(tile.contentBox.width * monScale)),
                    std::max(2.0, std::ceil(tile.contentBox.height * monScale)),
                };
                const CBox drawContentPx = scaleBoxFromCenter(srcContentPx, monCtrPx, gridScale);
                const int  fbW           = std::max(2, sc<int>(std::ceil(srcContentPx.width)));
                const int  fbH           = std::max(2, sc<int>(std::ceil(srcContentPx.height)));

                const float bdAlpha = (isActive ? 0.95f : (isHovered ? 0.75f : 0.30f)) * gridAlpha;
                drawRoundedRectPx(ctx, outPx, cardBd.modifyA(bdAlpha), sc<float>(12.0 * monScale * gridScale));
                drawRoundedRectPx(ctx, cardPx, cardBg, sc<float>(10.0 * monScale * gridScale));

                const int maxTitleW = sc<int>(std::floor(std::max(16.0, cardPx.width - 24.0 * monScale)));
                if (auto titleTex = getCachedTextTexture(tile.title, titleFg, titlePt, fontFam, 600, maxTitleW)) {
                    const double drawW = std::min(sc<double>(titleTex->m_size.x), std::max(1.0, cardPx.width - 24.0 * monScale));
                    const double tx    = cardPx.x + 12.0 * monScale * gridScale;
                    const double ty    = cardPx.y + (kCardHeaderH * monScale * gridScale - titleTex->m_size.y) * 0.5;
                    drawTexturePx(ctx, titleTex, {tx, ty, drawW, titleTex->m_size.y}, 0.95f * gridAlpha);
                }

                const bool fbValid = (i < g_state.gridTileFBs.size()) && g_state.gridTileFBs[i] && g_state.gridTileFBs[i]->isAllocated() &&
                    sc<int>(g_state.gridTileFBs[i]->m_size.x) == fbW && sc<int>(g_state.gridTileFBs[i]->m_size.y) == fbH && g_state.gridTileFBs[i]->m_drmFormat == fmt;
                const double ageSec      = (tile.lastRenderTime.time_since_epoch().count() != 0) ? std::chrono::duration<double>(now - tile.lastRenderTime).count() : 1.0;
                const bool   needsRender = tile.fbDirty || !fbValid || (ageSec >= 0.10);

                UP<Render::CRenderPass> tileSubPass;
                if (needsRender) {
                    tileSubPass = makeUnique<Render::CRenderPass>();
                    {
                        auto       redirect     = Render::IHyprRenderer::redirectPass(ctx, tileSubPass.get());
                        const bool prevSnapshot = ctx.m_renderingSnapshot;
                        ctx.m_renderingSnapshot = true;
                        g_state.inGridSubpass   = true;
                        g_state.gridWorkspace   = ws;
                        Render::CScopeGuard guard([&ctx, prevSnapshot] {
                            ctx.m_renderingSnapshot = prevSnapshot;
                            g_state.inGridSubpass   = false;
                            g_state.gridWorkspace.reset();
                        });
                        if (origFs && Fullscreen::controller()->getPresentedFullscreenWindow(ws)) {
                            origFs(thisptr, ctx, pMonitor, ws, time, Render::eSceneMode::WORKSPACE_WINDOWS);
                        } else {
                            renderWorkspaceTabBars(ctx, pMonitor, ws, false);
                            origNormal(thisptr, ctx, pMonitor, ws, time, Render::eSceneMode::WORKSPACE_WINDOWS);
                        }
                    }
                    sanitizeTransformedSubPass(*tileSubPass);
                    tile.fbDirty        = false;
                    tile.lastRenderTime = now;
                }

                pass.add(makeUnique<CPapyrusGridTilePassElement>(i, std::move(tileSubPass), drawContentPx, srcContentPx, fbW, fbH, tile.scale,
                                                                 Vector2D{tile.translate.x * monScale, tile.translate.y * monScale}, sc<float>(8.0 * monScale * gridScale), gridAlpha));
            }
        }

        void renderWorkspaceWithOptionalTransform(Render::IHyprRenderer* thisptr, Render::CRenderContext& ctx, PHLMONITOR pMonitor, PHLWORKSPACE pWorkspace,
                                                  const Time::steady_tp& time, Render::eSceneMode mode, OrigRenderWorkspaceWindowsFn orig) {
            if (!orig)
                return;

            if (g_state.inGridSubpass || mode != Render::eSceneMode::MONITOR || !pMonitor || !pWorkspace || pWorkspace->type() == Workspace::eWorkspaceType::SPECIAL) {
                orig(thisptr, ctx, pMonitor, pWorkspace, time, mode);
                return;
            }

            // Mode A: Multi-workspace overview grid on this monitor (draw strictly once for active workspace even during transitions).
            if (g_state.grid.active && g_state.grid.monitorId == pMonitor->m_id) {
                if (pWorkspace == pMonitor->m_activeWorkspace)
                    renderGridOverlay(thisptr, ctx, pMonitor, time);
                return;
            }

            // Mode B: Single-workspace 2D overview or manual scale_workspace.
            auto it = g_state.workspaces.find(wsPtr(pWorkspace));
            if (it == g_state.workspaces.end()) {
                renderWorkspaceTabBars(ctx, pMonitor, pWorkspace, true);
                orig(thisptr, ctx, pMonitor, pWorkspace, time, mode);
                return;
            }

            auto& st = it->second;
            if (!st.targetComputedThisFrame)
                computeWorkspaceTargetTransform(pWorkspace, pMonitor, st);
            st.targetComputedThisFrame = false;

            const bool transformed = (st.curScale < 0.999f) || (std::abs(st.curTranslate.x) > 0.5) || (std::abs(st.curTranslate.y) > 0.5);
            if (!transformed) {
                renderWorkspaceTabBars(ctx, pMonitor, pWorkspace, true);
                orig(thisptr, ctx, pMonitor, pWorkspace, time, mode);
                return;
            }

            const double             monScale = std::max(0.5, sc<double>(pMonitor->m_scale));
            auto&                    pass     = Render::IHyprRenderer::currentPass(ctx);
            Render::SRenderModifData modif;
            modif.modifs.emplace_back(Render::SRenderModifData::RMOD_TYPE_SCALE, st.curScale);
            modif.modifs.emplace_back(Render::SRenderModifData::RMOD_TYPE_TRANSLATE, Vector2D{st.curTranslate.x * monScale, st.curTranslate.y * monScale});

            auto subPass = makeUnique<Render::CRenderPass>();
            {
                auto       redirect     = Render::IHyprRenderer::redirectPass(ctx, subPass.get());
                const bool prevSnapshot = ctx.m_renderingSnapshot;
                ctx.m_renderingSnapshot = true;
                g_state.inOverviewPass    = true;
                g_state.overviewWorkspace = pWorkspace;
                Render::CScopeGuard guard([&ctx, prevSnapshot] {
                    ctx.m_renderingSnapshot = prevSnapshot;
                    g_state.inOverviewPass  = false;
                    g_state.overviewWorkspace.reset();
                });

                renderWorkspaceTabBars(ctx, pMonitor, pWorkspace, false);
                orig(thisptr, ctx, pMonitor, pWorkspace, time, mode);
            }
            sanitizeTransformedSubPass(*subPass);

            pass.add(makeUnique<CPapyrusOverviewPassElement>(std::move(subPass), std::move(modif)));
        }

        // Hook 1a: Workspace windows rendering (normal workspaces)
        void hkRenderWorkspaceWindows(Render::IHyprRenderer* thisptr, Render::CRenderContext& ctx, PHLMONITOR pMonitor, PHLWORKSPACE pWorkspace, const Time::steady_tp& time,
                                      Render::eSceneMode mode) {
            auto orig = rc<OrigRenderWorkspaceWindowsFn>(g_state.hkRenderWorkspaceWindows->m_original);
            renderWorkspaceWithOptionalTransform(thisptr, ctx, pMonitor, pWorkspace, time, mode, orig);
        }

        // Hook 1b: Workspace windows rendering (workspaces with presented fullscreen/maximized window)
        void hkRenderWorkspaceWindowsFullscreen(Render::IHyprRenderer* thisptr, Render::CRenderContext& ctx, PHLMONITOR pMonitor, PHLWORKSPACE pWorkspace,
                                                const Time::steady_tp& time, Render::eSceneMode mode) {
            auto orig = rc<OrigRenderWorkspaceWindowsFn>(g_state.hkRenderWorkspaceWindowsFullscreen->m_original);
            renderWorkspaceWithOptionalTransform(thisptr, ctx, pMonitor, pWorkspace, time, mode, orig);
        }

        // Hook 2: Bypass off-screen / cross-monitor culling for overview & multi-workspace grid passes.
        bool hkShouldRenderWindowInScene(Render::IHyprRenderer* thisptr, PHLWINDOW window, PHLMONITOR monitor, PHLWORKSPACE workspace, Render::eSceneMode mode) {
            auto orig = rc<OrigShouldRenderWindowFn>(g_state.hkShouldRenderWindow->m_original);
            if (g_state.inOverviewPass && mode == Render::eSceneMode::MONITOR) {
                if (auto targetWs = g_state.overviewWorkspace.lock(); targetWs && isWindowInWorkspace(window, targetWs))
                    return true;
            }
            if (g_state.inGridSubpass && mode == Render::eSceneMode::WORKSPACE_WINDOWS) {
                if (auto targetWs = g_state.gridWorkspace.lock(); targetWs && isWindowInWorkspace(window, targetWs))
                    return true;
            }
            return orig ? orig(thisptr, window, monitor, workspace, mode) : false;
        }

        // Hook 3: Per-window content scaling (`scale_content`).
        void hkSendWindowSize(Layout::CWindowTarget* thisptr, bool force) {
            auto orig = rc<OrigSendWindowSizeFn>(g_state.hkSendWindowSize->m_original);
            if (!thisptr)
                return;

            const auto w = thisptr->window();
            if (!w) {
                if (orig)
                    orig(thisptr, force);
                return;
            }

            const float s = getContentScale(w);
            if (std::abs(s - 1.0f) <= 0.001f) {
                if (g_state.windowScales.contains(w->metadata().stableID())) {
                    if (auto surf = w->wlSurface())
                        surf->m_fillIgnoreSmall = false;
                }
                if (orig)
                    orig(thisptr, force);
                return;
            }

            const Vector2D goalPos  = w->position(Desktop::View::IGeometric::GEOMETRIC_GOAL);
            const Vector2D goalSize = w->size(Desktop::View::IGeometric::GEOMETRIC_GOAL);
            if (goalSize.x <= 1.0 || goalSize.y <= 1.0) {
                if (orig)
                    orig(thisptr, force);
                return;
            }

            if (auto surf = w->wlSurface())
                surf->m_fillIgnoreSmall = true;

            const auto     mon        = w->m_monitor.lock() ? w->m_monitor.lock() : (w->m_workspace ? w->m_workspace->m_monitor.lock() : nullptr);
            const Vector2D scaledSize = {
                std::max(100.0, std::round(goalSize.x / sc<double>(s))),
                std::max(100.0, std::round(goalSize.y / sc<double>(s))),
            };
            w->backend().configure(CBox{goalPos, scaledSize}, mon, force);
        }

        void stepOverviewAnimation(const PHLMONITOR& mon) {
            const auto   now          = std::chrono::steady_clock::now();
            const double refreshHz    = std::max(30.0, sc<double>(mon->m_refreshRate));
            const double minFirstStep = 0.5 / refreshHz;
            const double animSpeed    = g_state.cfg.animSpeed ? std::clamp(sc<double>(g_state.cfg.animSpeed->value()), 2.0, 100.0) : 24.0;
            const bool   animOn       = compositorAnimationsEnabled();

            // Step Multi-Workspace Grid pop-in animation (~100ms snappy ease-out).
            if (g_state.grid.active && g_state.grid.monitorId == mon->m_id && g_state.grid.animating) {
                const double gridDur = std::min(0.105, OverviewAnim::durationFromAnimSpeed(animSpeed, true));
                if (!animOn || gridDur <= 0.001) {
                    g_state.grid.curScale          = 1.0f;
                    g_state.grid.curAlpha          = 1.0f;
                    g_state.grid.animating         = false;
                    g_state.grid.firstFramePending = false;
                } else {
                    double elapsed = std::chrono::duration<double>(now - g_state.grid.openTime).count();
                    if (g_state.grid.firstFramePending) {
                        g_state.grid.firstFramePending = false;
                        if (elapsed < minFirstStep) {
                            g_state.grid.openTime = now - std::chrono::duration_cast<std::chrono::steady_clock::duration>(std::chrono::duration<double>(minFirstStep));
                            elapsed               = minFirstStep;
                        }
                    }
                    const double u = std::clamp(elapsed / gridDur, 0.0, 1.0);
                    const double p = OverviewAnim::kCurveSnappy.eval(u);
                    if (u >= 1.0) {
                        g_state.grid.curScale  = 1.0f;
                        g_state.grid.curAlpha  = 1.0f;
                        g_state.grid.animating = false;
                    } else {
                        g_state.grid.curScale = sc<float>(0.94 + 0.06 * p);
                        g_state.grid.curAlpha = sc<float>(0.15 + 0.85 * p);
                        mon->scheduleFrame(Aquamarine::IOutput::AQ_SCHEDULE_CLIENT_UNKNOWN);
                    }
                }
            }

            const auto activeWs = mon->m_activeWorkspace;

            // Snap any non-active workspace on this monitor that was left mid-animation after a workspace switch.
            std::vector<Workspace::CHLWorkspace*> staleKeys;
            for (auto& [wptr, st] : g_state.workspaces) {
                if (!wptr || wptr == wsPtr(activeWs) || !st.animating)
                    continue;
                if (wptr->m_monitor.lock() != mon)
                    continue;
                st.curScale          = st.targetScale;
                st.curTranslate      = st.targetTranslate;
                st.animating         = false;
                st.firstFramePending = false;
                if (!st.overview && std::abs(st.manualScale - 1.0f) <= 0.001f && std::abs(st.curScale - 1.0f) <= 0.001f)
                    staleKeys.push_back(wptr);
            }
            for (auto* k : staleKeys)
                g_state.workspaces.erase(k);

            if (!activeWs || activeWs->type() == Workspace::eWorkspaceType::SPECIAL)
                return;

            auto it = g_state.workspaces.find(wsPtr(activeWs));
            if (it == g_state.workspaces.end())
                return;

            auto&          st       = it->second;
            const float    prevTgtS = st.targetScale;
            const Vector2D prevTgtT = st.targetTranslate;
            computeWorkspaceTargetTransform(activeWs, mon, st);
            st.targetComputedThisFrame = true;

            // Smoothly retarget if windows opened/moved/resized while Overview/Scale is active.
            const bool targetMoved = (std::abs(sc<double>(st.targetScale) - sc<double>(prevTgtS)) > 0.002) ||
                (std::abs(st.targetTranslate.x - prevTgtT.x) > 1.5) || (std::abs(st.targetTranslate.y - prevTgtT.y) > 1.5);
            if (targetMoved) {
                const bool exiting = (!st.overview && std::abs(st.manualScale - 1.0f) <= 0.001f);
                st.startScale        = st.curScale;
                st.startTranslate    = st.curTranslate;
                st.animStart         = now;
                st.animExiting       = exiting;
                st.animDurationSec   = OverviewAnim::durationFromAnimSpeed(animSpeed, exiting);
                st.firstFramePending = true;
                st.animating         = true;
            }

            if (!st.animating) {
                if (!st.overview && std::abs(st.manualScale - 1.0f) <= 0.001f && std::abs(st.curScale - 1.0f) <= 0.001f) {
                    g_state.workspaces.erase(it);
                    syncWorkspaceLayout(activeWs);
                    scheduleCleanupFrames(mon, 2);
                }
                return;
            }

            if (!animOn || st.animDurationSec <= 0.001) {
                st.curScale          = st.targetScale;
                st.curTranslate      = st.targetTranslate;
                st.animating         = false;
                st.firstFramePending = false;
                if (!st.overview && std::abs(st.manualScale - 1.0f) <= 0.001f && std::abs(st.curScale - 1.0f) <= 0.001f) {
                    g_state.workspaces.erase(it);
                    syncWorkspaceLayout(activeWs);
                    scheduleCleanupFrames(mon, 2);
                }
                return;
            }

            double elapsed = std::chrono::duration<double>(now - st.animStart).count();
            if (st.firstFramePending) {
                st.firstFramePending = false;
                if (elapsed < minFirstStep) {
                    st.animStart = now - std::chrono::duration_cast<std::chrono::steady_clock::duration>(std::chrono::duration<double>(minFirstStep));
                    elapsed      = minFirstStep;
                }
            }

            const double u = std::clamp(elapsed / st.animDurationSec, 0.0, 1.0);
            const double p = (st.animExiting ? OverviewAnim::kCurveSnappyOut : OverviewAnim::kCurveSnappy).eval(u);

            if (u >= 1.0 || (std::abs(sc<double>(st.targetScale) - sc<double>(st.curScale)) <= kScaleEpsilon &&
                             std::abs(st.targetTranslate.x - st.curTranslate.x) <= kTransEpsilon &&
                             std::abs(st.targetTranslate.y - st.curTranslate.y) <= kTransEpsilon)) {
                st.curScale     = st.targetScale;
                st.curTranslate = st.targetTranslate;
                st.animating    = false;

                if (!st.overview && std::abs(st.manualScale - 1.0f) <= 0.001f && std::abs(st.curScale - 1.0f) <= 0.001f) {
                    g_state.workspaces.erase(it);
                    syncWorkspaceLayout(activeWs);
                    scheduleCleanupFrames(mon, 2);
                }
                return;
            }

            st.curScale     = sc<float>(sc<double>(st.startScale) + (sc<double>(st.targetScale) - sc<double>(st.startScale)) * p);
            st.curTranslate = st.startTranslate + (st.targetTranslate - st.startTranslate) * p;
            mon->scheduleFrame(Aquamarine::IOutput::AQ_SCHEDULE_CLIENT_UNKNOWN);
        }

        // Fires BEFORE direct_scanout, solitary bypass, shouldRenderMonitor, and beginRender.
        // Ensures CDamageRing gets full-monitor damage on every swapchain buffer during special views and exit cleanup.
        void onRenderPreChecksEvent(PHLMONITOR mon) {
            if (!mon)
                return;

            stepOverviewAnimation(mon);

            if (isMonitorInSpecialView(mon)) {
                g_state.cleanupFrames[mon->m_id] = 3;
                mon->m_solitaryClient.reset();
                mon->m_damage.damageEntire();
                return;
            }

            if (auto it = g_state.cleanupFrames.find(mon->m_id); it != g_state.cleanupFrames.end() && it->second > 0) {
                mon->m_solitaryClient.reset();
                mon->m_damage.damageEntire();
                --it->second;
                if (it->second > 0)
                    mon->scheduleFrame(Aquamarine::IOutput::AQ_SCHEDULE_CLIENT_UNKNOWN);
                else
                    g_state.cleanupFrames.erase(it);
            }
        }

        void onRenderStageEvent(Event::SRenderStageEvent ev) {
            if (ev.stage != RENDER_POST_WINDOWS || !ev.monitor || !ev.context.has_value())
                return;
            renderVisualIndicators(ev.context->get(), ev.monitor);
            if (g_state.jump.active && g_state.jump.monitorId == ev.monitor->m_id)
                renderJumpBadges(ev.context->get(), ev.monitor);
        }
        bool isWindowPresentedInWorkspace(const PHLWINDOW& w, const PHLWORKSPACE& ws, const PHLWINDOW& fsWin) {
            if (!isWindowInWorkspace(w, ws))
                return false;
            if (!fsWin)
                return true;
            return w == fsWin || (w->isFloating() && w->presentation().shouldRenderOverFullscreen());
        }

    } // namespace

    SWorkspaceBounds computeWorkspaceBoundsLocal(const PHLWORKSPACE& ws, const PHLMONITOR& mon) {
        SWorkspaceBounds out;
        if (!ws || !mon)
            return out;

        const auto fsWin = Fullscreen::controller()->getPresentedFullscreenWindow(ws);

        double minX = std::numeric_limits<double>::max();
        double minY = std::numeric_limits<double>::max();
        double maxX = std::numeric_limits<double>::lowest();
        double maxY = std::numeric_limits<double>::lowest();

        for (const auto& w : Desktop::windowState()->windows()) {
            if (!isWindowPresentedInWorkspace(w, ws, fsWin))
                continue;
            const Vector2D pos = w->position(Desktop::View::IGeometric::GEOMETRIC_CURRENT) - mon->m_position;
            const Vector2D sz  = w->size(Desktop::View::IGeometric::GEOMETRIC_CURRENT);
            if (sz.x <= 1.0 || sz.y <= 1.0)
                continue;
            const double bdr = (w == fsWin) ? 0.0 : std::max(0.0, w->presentation().borderExtent());

            minX      = std::min(minX, pos.x - bdr);
            minY      = std::min(minY, pos.y - bdr);
            maxX      = std::max(maxX, pos.x + sz.x + bdr);
            maxY      = std::max(maxY, pos.y + sz.y + bdr);
            out.valid = true;
        }

        if (!fsWin) {
            if (auto* algo = findAlgoForWorkspace(ws)) {
                for (const auto& bar : algo->tabBars()) {
                    const double bx = bar.barRect.x - mon->m_position.x;
                    const double by = bar.barRect.y - mon->m_position.y;
                    minX            = std::min(minX, bx);
                    minY            = std::min(minY, by);
                    maxX            = std::max(maxX, bx + bar.barRect.w);
                    maxY            = std::max(maxY, by + bar.barRect.h);
                    out.valid       = true;
                }
            }
        }

        if (out.valid) {
            out.minPt = {minX, minY};
            out.maxPt = {maxX, maxY};
        }
        return out;
    }

    void computeWorkspaceTargetTransform(const PHLWORKSPACE& ws, const PHLMONITOR& mon, SWorkspaceViewState& st) {
        if (!ws || !mon)
            return;

        if (!st.overview && st.manualScale >= 0.999f) {
            st.targetScale     = 1.0f;
            st.targetTranslate = {0.0, 0.0};
            return;
        }

        const CBox     workGlobal = mon->logicalBoxMinusReserved();
        const Vector2D workPos    = workGlobal.pos() - mon->m_position;
        const Vector2D workSize   = workGlobal.size();
        const Vector2D workCenter = workPos + workSize * 0.5;

        const auto bounds = computeWorkspaceBoundsLocal(ws, mon);
        if (!bounds.valid) {
            st.targetScale     = st.overview ? 1.0f : std::clamp(st.manualScale, 0.15f, 1.0f);
            st.targetTranslate = workCenter - workCenter * sc<double>(st.targetScale);
            return;
        }

        const Vector2D bboxSize   = bounds.maxPt - bounds.minPt;
        const Vector2D bboxCenter = (bounds.minPt + bounds.maxPt) * 0.5;
        const double   padFrac    = g_state.cfg.padding ? std::clamp(sc<double>(g_state.cfg.padding->value()), 0.0, 0.25) : 0.04;

        if (st.overview) {
            const double availW = std::max(64.0, workSize.x * (1.0 - 2.0 * padFrac));
            const double availH = std::max(64.0, workSize.y * (1.0 - 2.0 * padFrac));
            const double fitX   = availW / std::max(1.0, bboxSize.x);
            const double fitY   = availH / std::max(1.0, bboxSize.y);
            const double s      = std::clamp(std::min({kMaxScale, fitX, fitY}), kMinScale, kMaxScale);

            st.targetScale     = sc<float>(s);
            st.targetTranslate = workCenter - bboxCenter * s;
        } else {
            const double s = std::clamp(sc<double>(st.manualScale), 0.15, kMaxScale);
            st.targetScale = sc<float>(s);

            Vector2D anchor = workCenter;
            if (auto active = Desktop::focusState()->window(); active && isWindowInWorkspace(active, ws)) {
                const Vector2D pos = active->position(Desktop::View::IGeometric::GEOMETRIC_CURRENT) - mon->m_position;
                const Vector2D sz  = active->size(Desktop::View::IGeometric::GEOMETRIC_CURRENT);
                anchor             = pos + sz * 0.5;
            }
            if (bboxSize.x * s <= workSize.x)
                anchor.x = bboxCenter.x;
            if (bboxSize.y * s <= workSize.y)
                anchor.y = bboxCenter.y;

            st.targetTranslate = workCenter - anchor * s;
        }
    }

    void rebuildWorkspaceGrid(const PHLMONITOR& mon) {
        g_state.grid.tiles.clear();
        if (!mon)
            return;

        const bool trailOnly = g_state.jump.active && g_state.jump.mode == eJumpMode::TRAILMARK;

        std::vector<PHLWORKSPACE> list;
        for (const auto& wsRef : State::Workspace::state()->workspaces()) {
            auto ws = wsRef.lock();
            if (!ws || ws->type() == Workspace::eWorkspaceType::SPECIAL)
                continue;
            if (trailOnly) {
                bool hasMark = false;
                for (const auto& w : Desktop::windowState()->windows()) {
                    if (!w || !w->mapped() || w->presentation().onSpecialWorkspace())
                        continue;
                    if ((w->m_workspace == ws || w->presentation().workspace() == ws) && isWindowInActiveTrail(w->metadata().stableID())) {
                        hasMark = true;
                        break;
                    }
                }
                if (!hasMark)
                    continue;
            } else if (ws->getWindowCount() == 0 && ws != mon->m_activeWorkspace) {
                continue;
            }
            list.push_back(ws);
        }

        if (list.empty() && mon->m_activeWorkspace)
            list.push_back(mon->m_activeWorkspace);

        std::sort(list.begin(), list.end(), [](const PHLWORKSPACE& a, const PHLWORKSPACE& b) {
            const auto na = a->numberedID();
            const auto nb = b->numberedID();
            if (na.has_value() && nb.has_value())
                return *na < *nb;
            if (na.has_value() != nb.has_value())
                return na.has_value();
            return a->displayName() < b->displayName();
        });

        const size_t n = list.size();
        if (n == 0)
            return;

        const CBox     workGlobal = mon->logicalBoxMinusReserved();
        const Vector2D workPos    = workGlobal.pos() - mon->m_position;
        const Vector2D workSize   = workGlobal.size();
        const double   padFrac    = g_state.cfg.padding ? std::clamp(sc<double>(g_state.cfg.padding->value()), 0.01, 0.2) : 0.04;
        const double   outerX     = workSize.x * padFrac;
        const double   outerY     = workSize.y * padFrac;
        const double   gridW      = std::max(100.0, workSize.x - 2.0 * outerX);
        const double   gridH      = std::max(100.0, workSize.y - 2.0 * outerY);

        const double monAspect  = std::clamp(workSize.x / std::max(1.0, workSize.y), 1.25, 1.85);
        const int    cols       = std::min<int>(sc<int>(n), std::max(1, sc<int>(std::ceil(std::sqrt(sc<double>(n))))));
        const int    rows       = std::max(1, sc<int>(std::ceil(sc<double>(n) / sc<double>(cols))));
        const double cellW      = std::max(80.0, (gridW - kCardGap * (cols - 1)) / cols);
        const double availH     = std::max(80.0, (gridH - kCardGap * (rows - 1)) / rows);
        const double contentW   = std::max(20.0, cellW - 2.0 * kCardInnerPad);
        const double idealH     = contentW / monAspect + kCardHeaderH + kCardInnerPad;
        const double cellH      = (n > 1) ? std::min(availH, std::max(120.0, idealH)) : availH;
        const double totalGridH = rows * cellH + (rows - 1) * kCardGap;
        const double gridStartY = workPos.y + outerY + (gridH - totalGridH) * 0.5;

        g_state.grid.tiles.reserve(n);

        for (size_t idx = 0; idx < n; ++idx) {
            const int    r         = sc<int>(idx) / cols;
            const int    c         = sc<int>(idx) % cols;
            const int    rowCount  = (r == rows - 1) ? sc<int>(n) - r * cols : cols;
            const double rowTotalW = rowCount * cellW + (rowCount - 1) * kCardGap;
            const double rowStartX = workPos.x + outerX + (gridW - rowTotalW) * 0.5;
            const double x         = rowStartX + c * (cellW + kCardGap);
            const double y         = gridStartY + r * (cellH + kCardGap);

            SWorkspaceTile tile;
            tile.workspace  = list[idx];
            tile.cardBox    = {x, y, cellW, cellH};
            tile.contentBox = {x + kCardInnerPad, y + kCardHeaderH, std::max(20.0, cellW - 2.0 * kCardInnerPad), std::max(20.0, cellH - kCardHeaderH - kCardInnerPad)};
            tile.title      = "WS " + list[idx]->displayName();

            const auto fsWin  = Fullscreen::controller()->getPresentedFullscreenWindow(list[idx]);
            const auto bounds = computeWorkspaceBoundsLocal(list[idx], mon);
            if (bounds.valid) {
                const Vector2D bboxSize   = bounds.maxPt - bounds.minPt;
                const Vector2D bboxCenter = (bounds.minPt + bounds.maxPt) * 0.5;
                const Vector2D innerCtr   = tile.contentBox.pos() + tile.contentBox.size() * 0.5;
                const double   fitX       = tile.contentBox.width / std::max(1.0, bboxSize.x);
                const double   fitY       = tile.contentBox.height / std::max(1.0, bboxSize.y);
                const double   s          = std::clamp(std::min({1.0, fitX, fitY}), 0.05, 1.0);

                tile.scale     = sc<float>(s);
                tile.translate = innerCtr - bboxCenter * s;

                // Push tiled windows first, then floating windows last so reverse-iteration click hit-testing prioritizes floating windows.
                for (int passIdx = 0; passIdx < 2; ++passIdx) {
                    const bool wantFloating = (passIdx == 1);
                    for (const auto& w : Desktop::windowState()->windows()) {
                        if (w->isFloating() != wantFloating)
                            continue;
                        if (!isWindowPresentedInWorkspace(w, list[idx], fsWin))
                            continue;
                        const Vector2D pos = w->position(Desktop::View::IGeometric::GEOMETRIC_CURRENT) - mon->m_position;
                        const Vector2D sz  = w->size(Desktop::View::IGeometric::GEOMETRIC_CURRENT);
                        if (sz.x <= 1.0 || sz.y <= 1.0)
                            continue;
                        CBox projected = {pos.x * s + tile.translate.x, pos.y * s + tile.translate.y, sz.x * s, sz.y * s};
                        tile.windows.push_back({w, projected});
                    }
                }
            }
            g_state.grid.tiles.push_back(std::move(tile));
        }
        g_state.grid.layoutDirty = false;
    }

    void startWorkspaceTransformAnim(const PHLWORKSPACE& ws, const PHLMONITOR& mon, SWorkspaceViewState& st, bool exiting) {
        const float    prevStartS = st.startScale;
        const float    prevTgtS   = st.targetScale;
        const bool     wasAnim    = st.animating;
        computeWorkspaceTargetTransform(ws, mon, st);

        const double animSpeed = g_state.cfg.animSpeed ? std::clamp(sc<double>(g_state.cfg.animSpeed->value()), 2.0, 100.0) : 24.0;
        double       durSec    = OverviewAnim::durationFromAnimSpeed(animSpeed, exiting);
        if (wasAnim) {
            const double curDist  = std::abs(sc<double>(st.targetScale) - sc<double>(st.curScale));
            const double fullDist = std::max(std::abs(sc<double>(prevTgtS) - sc<double>(prevStartS)), std::abs(sc<double>(st.targetScale) - 1.0));
            durSec                = OverviewAnim::retargetDuration(durSec, curDist, fullDist);
        }

        st.startScale              = st.curScale;
        st.startTranslate          = st.curTranslate;
        st.animStart               = std::chrono::steady_clock::now();
        st.animDurationSec         = durSec;
        st.animExiting             = exiting;
        st.firstFramePending       = true;
        st.targetComputedThisFrame = false;
        st.animating               = true;
    }

    void markGridDirty(bool invalidateFbs) {
        g_state.grid.layoutDirty = true;
        if (invalidateFbs) {
            for (auto& tile : g_state.grid.tiles)
                tile.fbDirty = true;
        }
    }

    void rebuildJumpTargets(const PHLMONITOR& mon) {
        g_state.jump.targets.clear();
        if (!g_state.jump.active || !mon)
            return;

        if (g_state.jump.mode == eJumpMode::WORKSPACES) {
            rebuildWorkspaceGrid(mon);
            const auto labels = generateJumpLabels(g_state.grid.tiles.size());
            for (size_t i = 0; i < g_state.grid.tiles.size() && i < labels.size(); ++i) {
                const auto& tile = g_state.grid.tiles[i];
                SJumpTarget t;
                t.label               = labels[i];
                t.workspace           = tile.workspace;
                t.screenCenterLogical = tile.cardBox.pos() + tile.cardBox.size() * 0.5;
                g_state.jump.targets.push_back(std::move(t));
            }
            return;
        }

        if ((g_state.jump.mode == eJumpMode::TRAILMARK || g_state.jump.mode == eJumpMode::ALL) && g_state.grid.active && g_state.grid.monitorId == mon->m_id) {
            rebuildWorkspaceGrid(mon);
            struct SMatch {
                PHLWINDOWREF    w;
                PHLWORKSPACEREF ws;
                Vector2D        ctr;
            };
            std::vector<SMatch>          matches;
            std::unordered_set<uint64_t> seen;
            for (const auto& tile : g_state.grid.tiles) {
                auto tileWs = tile.workspace.lock();
                for (const auto& gw : tile.windows) {
                    auto w = gw.window.lock();
                    if (!w)
                        continue;
                    const uint64_t sid = w->metadata().stableID();
                    if (g_state.jump.mode == eJumpMode::TRAILMARK && !isWindowInActiveTrail(sid))
                        continue;
                    seen.insert(sid);
                    matches.push_back({w, tile.workspace, gw.screenLogicalBox.pos() + gw.screenLogicalBox.size() * 0.5});
                }
                // Include hidden trailmarked background tabs on this workspace card.
                if (g_state.jump.mode == eJumpMode::TRAILMARK && tileWs) {
                    for (const auto& w : Desktop::windowState()->windows()) {
                        if (!w || !w->mapped() || w->presentation().onSpecialWorkspace())
                            continue;
                        if (w->m_workspace != tileWs && w->presentation().workspace() != tileWs)
                            continue;
                        const uint64_t sid = w->metadata().stableID();
                        if (seen.contains(sid) || !isWindowInActiveTrail(sid))
                            continue;
                        seen.insert(sid);
                        matches.push_back({w, tile.workspace, tile.contentBox.pos() + tile.contentBox.size() * 0.5});
                    }
                }
            }
            const auto labels = generateJumpLabels(matches.size());
            for (size_t i = 0; i < matches.size() && i < labels.size(); ++i) {
                SJumpTarget t;
                t.label               = labels[i];
                t.window              = matches[i].w;
                t.workspace           = matches[i].ws;
                t.screenCenterLogical = matches[i].ctr;
                g_state.jump.targets.push_back(std::move(t));
            }
            return;
        }

        const auto ws = mon->m_activeWorkspace;
        if (!ws)
            return;

        double   scale     = 1.0;
        Vector2D translate = {0.0, 0.0};
        if (auto it = g_state.workspaces.find(wsPtr(ws)); it != g_state.workspaces.end()) {
            scale     = sc<double>(it->second.curScale);
            translate = it->second.curTranslate;
        }

        if (g_state.jump.mode == eJumpMode::TABS) {
            if (auto* algo = findAlgoForWorkspace(ws)) {
                struct STabTarget {
                    PHLWINDOWREF w;
                    uint64_t     groupId = 0;
                    size_t       tabIdx  = 0;
                    Vector2D     ctr;
                };
                std::vector<STabTarget> tabTargets;
                for (const auto& bar : algo->tabBars()) {
                    for (size_t i = 0; i < bar.segments.size(); ++i) {
                        const auto& seg = bar.segments[i];
                        auto        w   = findWindowByStableId(seg.windowId);
                        if (!w)
                            continue;
                        const Vector2D localCtr = Vector2D{seg.rect.x + seg.rect.w * 0.5, seg.rect.y + seg.rect.h * 0.5} - mon->m_position;
                        tabTargets.push_back({w, bar.groupNodeId, i, localCtr * scale + translate});
                    }
                }
                const auto labels = generateJumpLabels(tabTargets.size());
                for (size_t i = 0; i < tabTargets.size() && i < labels.size(); ++i) {
                    SJumpTarget t;
                    t.label               = labels[i];
                    t.window              = tabTargets[i].w;
                    t.workspace           = ws;
                    t.tabGroupNodeId      = tabTargets[i].groupId;
                    t.tabIndex            = tabTargets[i].tabIdx;
                    t.screenCenterLogical = tabTargets[i].ctr;
                    g_state.jump.targets.push_back(std::move(t));
                }
            }
            return;
        }

        const auto             fsWin = Fullscreen::controller()->getPresentedFullscreenWindow(ws);
        std::vector<PHLWINDOW> wins;
        for (const auto& w : Desktop::windowState()->windows()) {
            if (g_state.jump.mode == eJumpMode::TRAILMARK) {
                if (!w || !w->mapped() || w->presentation().onSpecialWorkspace())
                    continue;
                if (w->m_workspace != ws && w->presentation().workspace() != ws)
                    continue;
                if (!isWindowInActiveTrail(w->metadata().stableID()))
                    continue;
                wins.push_back(w);
                continue;
            }
            if (!isWindowPresentedInWorkspace(w, ws, fsWin))
                continue;
            if (g_state.jump.mode == eJumpMode::FLOATING && !w->isFloating())
                continue;
            if (g_state.jump.mode == eJumpMode::TILING && w->isFloating())
                continue;
            wins.push_back(w);
        }

        std::sort(wins.begin(), wins.end(), [](const PHLWINDOW& a, const PHLWINDOW& b) {
            const auto pa = a->position(Desktop::View::IGeometric::GEOMETRIC_CURRENT);
            const auto pb = b->position(Desktop::View::IGeometric::GEOMETRIC_CURRENT);
            if (std::abs(pa.x - pb.x) > 24.0)
                return pa.x < pb.x;
            return pa.y < pb.y;
        });

        const auto labels = generateJumpLabels(wins.size());
        for (size_t i = 0; i < wins.size() && i < labels.size(); ++i) {
            SJumpTarget t;
            t.label     = labels[i];
            t.window    = wins[i];
            t.workspace = ws;
            g_state.jump.targets.push_back(std::move(t));
        }
        updateJumpTargetPositions(mon);
    }

    // Lightweight per-frame screen-center re-projection for frozen jump targets (never reshuffles labels).
    void updateJumpTargetPositions(const PHLMONITOR& mon) {
        if (!g_state.jump.active || !mon || g_state.jump.targets.empty())
            return;

        if (g_state.jump.mode == eJumpMode::WORKSPACES) {
            for (auto& t : g_state.jump.targets) {
                auto tws = t.workspace.lock();
                if (!tws)
                    continue;
                for (const auto& tile : g_state.grid.tiles) {
                    if (tile.workspace.lock() == tws) {
                        t.screenCenterLogical = tile.cardBox.pos() + tile.cardBox.size() * 0.5;
                        break;
                    }
                }
            }
            return;
        }

        if ((g_state.jump.mode == eJumpMode::TRAILMARK || g_state.jump.mode == eJumpMode::ALL) && g_state.grid.active && g_state.grid.monitorId == mon->m_id) {
            for (auto& t : g_state.jump.targets) {
                auto tw  = t.window.lock();
                auto tws = t.workspace.lock();
                if (!tw)
                    continue;
                bool found = false;
                for (const auto& tile : g_state.grid.tiles) {
                    for (const auto& gw : tile.windows) {
                        if (gw.window.lock() == tw) {
                            t.screenCenterLogical = gw.screenLogicalBox.pos() + gw.screenLogicalBox.size() * 0.5;
                            found                 = true;
                            break;
                        }
                    }
                    if (found)
                        break;
                    if (tws && tile.workspace.lock() == tws)
                        t.screenCenterLogical = tile.contentBox.pos() + tile.contentBox.size() * 0.5;
                }
            }
            return;
        }

        const auto ws = mon->m_activeWorkspace;
        if (!ws)
            return;

        double   scale     = 1.0;
        Vector2D translate = {0.0, 0.0};
        if (auto it = g_state.workspaces.find(wsPtr(ws)); it != g_state.workspaces.end()) {
            scale     = sc<double>(it->second.curScale);
            translate = it->second.curTranslate;
        }

        auto* algo = findAlgoForWorkspace(ws);
        if (g_state.jump.mode == eJumpMode::TABS) {
            if (!algo)
                return;
            for (auto& t : g_state.jump.targets) {
                for (const auto& bar : algo->tabBars()) {
                    if (bar.groupNodeId == t.tabGroupNodeId && t.tabIndex < bar.segments.size()) {
                        const auto&    seg      = bar.segments[t.tabIndex];
                        const Vector2D localCtr = Vector2D{seg.rect.x + seg.rect.w * 0.5, seg.rect.y + seg.rect.h * 0.5} - mon->m_position;
                        t.screenCenterLogical   = localCtr * scale + translate;
                        break;
                    }
                }
            }
            return;
        }

        for (auto& t : g_state.jump.targets) {
            auto w = t.window.lock();
            if (!w)
                continue;
            if (w->isHidden() && algo) {
                const uint64_t sid       = w->metadata().stableID();
                bool           foundSeg  = false;
                for (const auto& bar : algo->tabBars()) {
                    for (const auto& seg : bar.segments) {
                        if (std::find(seg.subtreeWindowIds.begin(), seg.subtreeWindowIds.end(), sid) != seg.subtreeWindowIds.end()) {
                            const Vector2D localCtr = Vector2D{seg.rect.x + seg.rect.w * 0.5, seg.rect.y + seg.rect.h * 0.5} - mon->m_position;
                            t.screenCenterLogical   = localCtr * scale + translate;
                            foundSeg                = true;
                            break;
                        }
                    }
                    if (foundSeg)
                        break;
                }
                if (foundSeg)
                    continue;
            }
            const Vector2D pos    = w->position(Desktop::View::IGeometric::GEOMETRIC_CURRENT) - mon->m_position;
            const Vector2D sz     = w->size(Desktop::View::IGeometric::GEOMETRIC_CURRENT);
            t.screenCenterLogical = (pos + sz * 0.5) * scale + translate;
        }
    }

    bool installRenderHooks() {
        auto findHook = [](const std::string& name, const auto& pred) -> void* {
            const auto matches = HyprlandAPI::findFunctionsByName(g_state.handle, name);
            for (const auto& m : matches) {
                if (pred(m.demangled))
                    return m.address;
            }
            return nullptr;
        };

        void* addrRenderWsWins = findHook("renderWorkspaceWindows", [](const std::string& d) {
            return d.contains("IHyprRenderer::renderWorkspaceWindows(") && d.contains("eSceneMode") && !d.contains("Fullscreen");
        });
        void* addrRenderWsWinsFs = findHook("renderWorkspaceWindowsFullscreen", [](const std::string& d) {
            return d.contains("IHyprRenderer::renderWorkspaceWindowsFullscreen(") && d.contains("eSceneMode");
        });
        void* addrShouldRender = findHook("shouldRenderWindowInScene", [](const std::string& d) {
            return d.contains("IHyprRenderer::shouldRenderWindowInScene(");
        });
        void* addrSendWinSize = findHook("sendWindowSize", [](const std::string& d) {
            return d.contains("Layout::CWindowTarget::sendWindowSize(");
        });

        if (!addrRenderWsWins || !addrRenderWsWinsFs || !addrShouldRender || !addrSendWinSize)
            return false;

        g_state.hkRenderWorkspaceWindows           = HyprlandAPI::createFunctionHook(g_state.handle, addrRenderWsWins, rc<void*>(&hkRenderWorkspaceWindows));
        g_state.hkRenderWorkspaceWindowsFullscreen = HyprlandAPI::createFunctionHook(g_state.handle, addrRenderWsWinsFs, rc<void*>(&hkRenderWorkspaceWindowsFullscreen));
        g_state.hkShouldRenderWindow               = HyprlandAPI::createFunctionHook(g_state.handle, addrShouldRender, rc<void*>(&hkShouldRenderWindowInScene));
        g_state.hkSendWindowSize                   = HyprlandAPI::createFunctionHook(g_state.handle, addrSendWinSize, rc<void*>(&hkSendWindowSize));

        const bool ok = g_state.hkRenderWorkspaceWindows && g_state.hkRenderWorkspaceWindows->hook() &&
                        g_state.hkRenderWorkspaceWindowsFullscreen && g_state.hkRenderWorkspaceWindowsFullscreen->hook() &&
                        g_state.hkShouldRenderWindow && g_state.hkShouldRenderWindow->hook() &&
                        g_state.hkSendWindowSize && g_state.hkSendWindowSize->hook();
        if (!ok) {
            removeRenderHooks();
            return false;
        }

        g_state.onRenderPreChecks = Event::bus()->m_events.render.preChecks.listen(onRenderPreChecksEvent);
        g_state.onRenderStage     = Event::bus()->m_events.render.stage.listen(onRenderStageEvent);
        return true;
    }

    void releaseGridFramebuffers() {
        for (auto& fb : g_state.gridTileFBs) {
            if (fb)
                fb->release();
        }
        g_state.gridTileFBs.clear();
    }

    void removeRenderHooks() {
        g_state.onRenderPreChecks.reset();
        g_state.onRenderStage.reset();
        g_state.textCache.clear();
        releaseGridFramebuffers();

        auto unhook = [](CFunctionHook*& h) {
            if (h) {
                HyprlandAPI::removeFunctionHook(g_state.handle, h);
                h = nullptr;
            }
        };
        unhook(g_state.hkSendWindowSize);
        unhook(g_state.hkShouldRenderWindow);
        unhook(g_state.hkRenderWorkspaceWindowsFullscreen);
        unhook(g_state.hkRenderWorkspaceWindows);
    }

} // namespace Papyrus
