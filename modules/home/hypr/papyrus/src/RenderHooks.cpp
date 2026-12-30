#include "PapyrusLayout.hpp"

#if __has_include(<hyprland/src/output/MonitorWindowTransaction.hpp>)
#include <hyprland/src/output/MonitorWindowTransaction.hpp>
#define PAPYRUS_HAS_MONITOR_WINDOW_TX 1
#else
#define PAPYRUS_HAS_MONITOR_WINDOW_TX 0
#endif
#include <hyprland/src/render/ElementRenderer.hpp>
#if __has_include(<hyprland/src/render/SurfaceGeometry.hpp>)
#include <hyprland/src/render/SurfaceGeometry.hpp>
#define PAPYRUS_HAS_SURFACE_GEOMETRY 1
#else
#define PAPYRUS_HAS_SURFACE_GEOMETRY 0
#endif
#if __has_include(<hyprland/src/render/decorations/BorderGeometry.hpp>)
#include <hyprland/src/render/decorations/BorderGeometry.hpp>
#endif
#if __has_include(<hyprland/src/render/OpenGL.hpp>)
#include <hyprland/src/render/OpenGL.hpp>
#define PAPYRUS_HAS_OPENGL_HEADER 1
#else
#define PAPYRUS_HAS_OPENGL_HEADER 0
#endif

#include <algorithm>
#include <cctype>
#include <cmath>
#include <format>
#include <limits>
#include <type_traits>

namespace __attribute__((visibility("hidden"))) Papyrus {

    namespace {
        using OrigRenderWorkspaceWindowsFn = void (*)(Render::IHyprRenderer*, Render::CRenderContext&, PHLMONITOR, PHLWORKSPACE, const Time::steady_tp&, Render::eSceneMode);
        using OrigShouldRenderWindowFn     = bool (*)(Render::IHyprRenderer*, PHLWINDOW, PHLMONITOR, PHLWORKSPACE, Render::eSceneMode);
        using OrigSendWindowSizeFn         = void (*)(Layout::CWindowTarget*, bool);
        using OrigCalculateUVForSurfaceFn  = void (*)(Render::IElementRenderer*, Render::CRenderContext&, PHLWINDOW, SP<CWLSurfaceResource>, PHLMONITOR, bool, const Vector2D&,
                                                      const Vector2D&, bool);
#if PAPYRUS_HAS_SURFACE_GEOMETRY
        using OrigWindowSubsurfaceScaleFn  = Vector2D (*)(PHLWINDOW);
#endif
#if PAPYRUS_HAS_OUTPUT_DAMAGE
        using OrigDamageSurfaceFn          = void (*)(SP<CWLSurfaceResource>, double, double, double);
#else
        using OrigDamageSurfaceFn          = void (*)(Render::IHyprRenderer*, SP<CWLSurfaceResource>, double, double, double);
#endif
#if PAPYRUS_HAS_MONITOR_WINDOW_TX
        using OrigMatchesPendingResizeFn   = bool (*)(const Monitor::CMonitorWindowTransaction*, PHLWINDOW);
#endif
        using OrigDrawTransformedWindowFn  = void (*)(Render::IElementRenderer*, Render::CRenderContext&, WP<CTransformedWindowPassElement>, const CRegion&);
#if PAPYRUS_HAS_OPENGL_HEADER
        using OrigRenderRectWithBlurFn     = void (*)(Render::GL::CHyprOpenGLImpl*, Render::CRenderContext&, const CBox&, const CHyprColor&,
                                                      const Render::GL::CHyprOpenGLImpl::SRectRenderData&);
        using OrigRenderTextureWithBlurFn  = void (*)(Render::GL::CHyprOpenGLImpl*, Render::CRenderContext&, SP<Render::ITexture>, const CBox&,
                                                      const Render::GL::CHyprOpenGLImpl::STextureRenderData&);
#endif

        // Compile-time ABI signature guards against Hyprland headers.
        static_assert(std::is_same_v<decltype(&Layout::CWindowTarget::sendWindowSize), void (Layout::CWindowTarget::*)(bool)>);
#if PAPYRUS_HAS_SURFACE_GEOMETRY
        static_assert(std::is_same_v<decltype(&Render::windowSubsurfaceScale), Vector2D (*)(PHLWINDOW)>);
#endif
#if PAPYRUS_HAS_OUTPUT_DAMAGE
        static_assert(std::is_same_v<decltype(&Monitor::Damage::surface), void (*)(SP<CWLSurfaceResource>, double, double, double)>);
#else
        static_assert(std::is_same_v<decltype(&Render::IHyprRenderer::damageSurface), void (Render::IHyprRenderer::*)(SP<CWLSurfaceResource>, double, double, double)>);
#endif

        struct SRendererProbe : Render::IHyprRenderer {
            static constexpr void (Render::IHyprRenderer::*kRenderWs)(Render::CRenderContext&, PHLMONITOR, PHLWORKSPACE, const Time::steady_tp&, Render::eSceneMode) =
                &SRendererProbe::renderWorkspaceWindows;
            static constexpr void (Render::IHyprRenderer::*kRenderWsFs)(Render::CRenderContext&, PHLMONITOR, PHLWORKSPACE, const Time::steady_tp&, Render::eSceneMode) =
                &SRendererProbe::renderWorkspaceWindowsFullscreen;
        };
        static_assert(std::is_member_function_pointer_v<decltype(SRendererProbe::kRenderWs)>);
        static_assert(std::is_member_function_pointer_v<decltype(SRendererProbe::kRenderWsFs)>);

        constexpr double kMinScale            = 0.08;
        constexpr double kMaxScale            = 1.0;
        constexpr double kScaleEpsilon        = 0.0008;
        constexpr double kTransEpsilon        = 0.35;
        constexpr double kCardGap             = 18.0;
        constexpr double kCardHeaderH         = 28.0;
        constexpr double kCardInnerPad        = 10.0;
        constexpr int    kMaxGridTilesPerTick = 2;
        constexpr double kGridStaleRefreshSec = 0.50;

        int g_cachedMaxTextureSize = 0;

        int maxGridFramebufferDim() {
            if (g_cachedMaxTextureSize <= 0) {
                GLint maxTex = 0;
                glGetIntegerv(GL_MAX_TEXTURE_SIZE, &maxTex);
                g_cachedMaxTextureSize = (maxTex >= 512) ? sc<int>(maxTex) : 4096;
            }
            return g_cachedMaxTextureSize;
        }

        bool isWindowInWorkspace(const PHLWINDOW& w, const PHLWORKSPACE& ws, bool excludePinned = true) {
            if (!w || !ws || !w->mapped() || w->isHidden())
                return false;
            if (excludePinned && (w->m_state & Desktop::View::WINDOW_STATE_PINNED))
                return false;
            const bool wsIsSpecial = (ws->type() == Workspace::eWorkspaceType::SPECIAL);
            if (windowOnSpecialWorkspace(w) != wsIsSpecial)
                return false;
            return windowPresentationWorkspace(w) == ws;
        }

        bool isWindowPresentedInWorkspace(const PHLWINDOW& w, const PHLWORKSPACE& ws, const PHLWINDOW& fsWin, bool excludePinned = true) {
            if (!isWindowInWorkspace(w, ws, excludePinned))
                return false;
            if (!fsWin)
                return true;
            return w == fsWin || (w->isFloating() && windowShouldRenderOverFullscreen(w));
        }

        // Prefer GEOMETRIC_GOAL when valid so animating windows do not trigger endless overview retarget loops.
        CBox windowTargetBoxGlobal(const PHLWINDOW& w) {
            const Vector2D goalSz = w->size(Desktop::View::IGeometric::GEOMETRIC_GOAL);
            if (goalSz.x > 1.0 && goalSz.y > 1.0)
                return {w->position(Desktop::View::IGeometric::GEOMETRIC_GOAL), goalSz};
            return {w->position(Desktop::View::IGeometric::GEOMETRIC_CURRENT), w->size(Desktop::View::IGeometric::GEOMETRIC_CURRENT)};
        }

        SP<Render::ITexture> getCachedTextTexture(const std::string& text, const CHyprColor& color, int fontPt, const std::string& fontFamily, int weight = 700,
                                                  int maxWidth = 0) {
            if (text.empty())
                return nullptr;
            const auto key = std::format("{}|{:08x}|{}|{}|{}|{}", fontPt, color.getAsHex(), weight, maxWidth, fontFamily, text);
            if (auto it = g_state.textCache.find(key); it != g_state.textCache.end()) {
                g_state.textCacheLru.splice(g_state.textCacheLru.begin(), g_state.textCacheLru, it->second.lruIt);
                return it->second.texture;
            }

            auto tex = Render::renderer()->renderText(text, color, fontPt, false, fontFamily, maxWidth, weight);
            if (!tex && !fontFamily.empty())
                tex = Render::renderer()->renderText(text, color, fontPt, false, "", maxWidth, weight);
            if (!tex)
                return nullptr;

            while (g_state.textCache.size() >= SPluginState::kMaxTextCacheEntries && !g_state.textCacheLru.empty()) {
                const std::string victim = g_state.textCacheLru.back();
                g_state.textCacheLru.pop_back();
                g_state.textCache.erase(victim);
            }

            g_state.textCacheLru.push_front(key);
            g_state.textCache.emplace(key, STextCacheEntry{tex, g_state.textCacheLru.begin()});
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

        void drawClippedRoundedRectPx(Render::CRenderContext& ctx, const CBox& boxPx, const CHyprColor& color, float roundPx, const CRegion& occludersPx) {
            if (boxPx.width <= 0.5 || boxPx.height <= 0.5)
                return;
            if (occludersPx.empty() || occludersPx.copy().intersect(boxPx).empty()) {
                drawRoundedRectPx(ctx, boxPx, color, roundPx);
                return;
            }
            const CRegion visible = CRegion(boxPx).subtract(occludersPx);
            if (visible.empty())
                return;
            visible.forEachRect([&](const pixman_box32_t& r) {
                const CBox piece{sc<double>(r.x1), sc<double>(r.y1), sc<double>(r.x2 - r.x1), sc<double>(r.y2 - r.y1)};
                drawRoundedRectPx(ctx, piece, color, 0.0f);
            });
        }

        void drawClippedBorderFramePx(Render::CRenderContext& ctx, const CBox& boxPx, const CHyprColor& color, double thicknessPx, const CRegion& occludersPx) {
            const double t = std::max(1.0, thicknessPx);
            drawClippedRoundedRectPx(ctx, {boxPx.x, boxPx.y, boxPx.width, t}, color, 0.0f, occludersPx);
            drawClippedRoundedRectPx(ctx, {boxPx.x, boxPx.y + boxPx.height - t, boxPx.width, t}, color, 0.0f, occludersPx);
            drawClippedRoundedRectPx(ctx, {boxPx.x, boxPx.y, t, boxPx.height}, color, 0.0f, occludersPx);
            drawClippedRoundedRectPx(ctx, {boxPx.x + boxPx.width - t, boxPx.y, t, boxPx.height}, color, 0.0f, occludersPx);
        }

        void drawTexturePx(Render::CRenderContext& ctx, const SP<Render::ITexture>& tex, const CBox& boxPx, float alpha = 1.0f) {
            if (!tex || tex->m_size.x <= 0 || tex->m_size.y <= 0 || boxPx.width <= 0.5 || boxPx.height <= 0.5)
                return;
            CTexPassElement::SRenderData data;
            data.tex = tex;
            data.box = boxPx;
            data.a   = alpha;
            Render::IHyprRenderer::currentPass(ctx).add(makeUnique<CTexPassElement>(data));
        }

        // Aspect-ratio-preserving texture fit within (availW x availH), optionally scaled by extraScale.
        std::pair<double, double> fitTexturePreservingAspect(const SP<Render::ITexture>& tex, double availW, double availH, double extraScale = 1.0) {
            const double texW = std::max(1.0, sc<double>(tex->m_size.x)) * extraScale;
            const double texH = std::max(1.0, sc<double>(tex->m_size.y)) * extraScale;
            const double fit  = std::min({1.0, std::max(1.0, availW) / texW, std::max(1.0, availH) / texH});
            return {texW * fit, texH * fit};
        }

        CHyprColor cfgColor(const SP<Config::Values::CColorValue>& val, CHyprColor fallback) {
            return val ? CHyprColor(sc<uint64_t>(val->value())) : fallback;
        }

        bool isTabBarPinned(const CPapyrusModel& model, const STabBarLayout& bar) {
            if (model.isTreeMode() || bar.segments.empty())
                return false;
            if (const auto loc = model.findWindow(bar.segments.front().windowId)) {
                if (loc->first < model.strips.size())
                    return model.strips[loc->first].pin != ePin::None;
            }
            return false;
        }

        // Collect floating & pinned window pixel boxes on this monitor for clipping visual overlays / pinned bars.
        CRegion collectFloatingAndPinnedOccludersPx(const PHLMONITOR& mon, const PHLWORKSPACE& ws, double wsScale, const Vector2D& wsTrans, const Vector2D& wsAnimOff,
                                                    double monScale, const PHLWINDOW& stopBeforeWindow = nullptr) {
            CRegion occluders;
            if (!mon)
                return occluders;

            const bool wsIsSpecial = ws && (ws->type() == Workspace::eWorkspaceType::SPECIAL);
            const auto& wins       = Desktop::windowState()->windows();
            bool        passedStop = (stopBeforeWindow == nullptr);

            for (const auto& w : wins) {
                if (!w)
                    continue;
                if (stopBeforeWindow && w == stopBeforeWindow) {
                    passedStop = true;
                    continue;
                }
                if (!passedStop)
                    continue;
                if (!w->mapped() || w->isHidden())
                    continue;

                const bool isPinned = sc<bool>(w->m_state & Desktop::View::WINDOW_STATE_PINNED);
                if (!isPinned && !w->isFloating())
                    continue;

                if (isPinned) {
                    if (w->m_monitor.lock() != mon)
                        continue;
                    const Vector2D pos = w->position(Desktop::View::IGeometric::GEOMETRIC_CURRENT) - mon->m_position;
                    const Vector2D sz  = w->size(Desktop::View::IGeometric::GEOMETRIC_CURRENT);
                    const double   bdr = std::max(0.0, windowBorderExtent(w));
                    occluders.add(CBox{(pos.x - bdr) * monScale, (pos.y - bdr) * monScale, (sz.x + 2.0 * bdr) * monScale, (sz.y + 2.0 * bdr) * monScale});
                    continue;
                }

                if (!ws || windowOnSpecialWorkspace(w) != wsIsSpecial || windowPresentationWorkspace(w) != ws)
                    continue;
                const Vector2D pos = (w->position(Desktop::View::IGeometric::GEOMETRIC_CURRENT) - mon->m_position + wsAnimOff) * wsScale + wsTrans;
                const Vector2D sz  = w->size(Desktop::View::IGeometric::GEOMETRIC_CURRENT) * wsScale;
                const double   bdr = std::max(0.0, windowBorderExtent(w)) * wsScale;
                occluders.add(CBox{(pos.x - bdr) * monScale, (pos.y - bdr) * monScale, (sz.x + 2.0 * bdr) * monScale, (sz.y + 2.0 * bdr) * monScale});
            }
            return occluders;
        }

        // Renders hy3-style Stylix tab bars using native Hyprland pass elements (CRectPassElement + CBorderPassElement + optional CTexPassElement).
        // Queued directly BEFORE workspace windows inside normal, overview, special, capture, and grid FBO passes so floating/pinned windows render cleanly on top.
        void renderWorkspaceTabBars(Render::CRenderContext& ctx, const PHLMONITOR& mon, const PHLWORKSPACE& ws, bool applyWsAnim, bool pinnedOnly = false,
                                    const CRegion* floatingOccludersPx = nullptr) {
            if (!mon || !ws)
                return;
            if (presentedFullscreenWindow(ws))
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
            const Vector2D wsAnimOff = (applyWsAnim && ws->m_renderOffset) ? ws->m_renderOffset->value() : Vector2D{0.0, 0.0};

            const double      radiusPx      = std::max(0.0, sc<double>(g_state.cfg.tabsRadius ? g_state.cfg.tabsRadius->value() : 6L)) * monScale;
            const int         rawBdLogical  = std::clamp(sc<int>(g_state.cfg.tabsBorderWidth ? g_state.cfg.tabsBorderWidth->value() : 2L), 0, 8);
            const bool        renderText    = g_state.cfg.tabsRenderText ? g_state.cfg.tabsRenderText->value() : false;
            const bool        textCenter    = g_state.cfg.tabsTextCenter ? g_state.cfg.tabsTextCenter->value() : true;
            const std::string fontFam       = g_state.cfg.tabsTextFont ? g_state.cfg.tabsTextFont->value() : std::string("Sans");
            const int         fontPt        = std::max(8, sc<int>(std::round(sc<double>(g_state.cfg.tabsTextHeight ? g_state.cfg.tabsTextHeight->value() : 8L) * monScale)));
            const double      textPadPx     = std::max(0.0, sc<double>(g_state.cfg.tabsTextPadding ? g_state.cfg.tabsTextPadding->value() : 3L)) * monScale;
            const bool        cullOffscreen = !g_state.inOverviewPass && !g_state.inGridSubpass;
            const CBox        monViewPx     = {0.0, 0.0, mon->m_transformedSize.x, mon->m_transformedSize.y};

            const auto wsMon      = ws->m_monitor.lock() ? ws->m_monitor.lock() : mon;
            const bool monFocused = (Desktop::focusState()->monitor() == wsMon);
            const bool wsActive   = wsMon && ((ws->type() == Workspace::eWorkspaceType::SPECIAL) ? (wsMon->m_activeSpecialWorkspace == ws) : (wsMon->m_activeWorkspace == ws));
            auto&      pass       = Render::IHyprRenderer::currentPass(ctx);

            // Build O(1) stableID -> window map once per call instead of O(T * W) scans.
            std::unordered_map<uint64_t, PHLWINDOW> winById;
            for (const auto& w : Desktop::windowState()->windows()) {
                if (w && w->mapped() && (w->m_workspace == ws || windowPresentationWorkspace(w) == ws))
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

            // Optional CSV hex RGB accents for consecutive tabs (childIndex >= 1), keeping tab 0 in primary color.
            std::vector<CHyprColor> consecutiveAccents;
            if (g_state.cfg.tabsColConsecutiveAccents) {
                const std::string& rawCsv = g_state.cfg.tabsColConsecutiveAccents->value();
                size_t             start  = 0;
                while (start < rawCsv.size()) {
                    const size_t comma = rawCsv.find(',', start);
                    std::string  tok   = rawCsv.substr(start, comma == std::string::npos ? std::string::npos : (comma - start));
                    // Trim whitespace and optional leading '#'
                    tok.erase(0, tok.find_first_not_of(" \t\r\n#"));
                    if (const size_t end = tok.find_last_not_of(" \t\r\n"); end != std::string::npos)
                        tok.erase(end + 1);
                    else
                        tok.clear();
                    if (tok.size() == 6 && std::ranges::all_of(tok, [](unsigned char c) { return std::isxdigit(c) != 0; })) {
                        try {
                            const uint32_t rgb = static_cast<uint32_t>(std::stoul(tok, nullptr, 16));
                            const float    r   = static_cast<float>((rgb >> 16) & 0xFFu) / 255.0f;
                            const float    g   = static_cast<float>((rgb >> 8) & 0xFFu) / 255.0f;
                            const float    b   = static_cast<float>(rgb & 0xFFu) / 255.0f;
                            consecutiveAccents.emplace_back(r, g, b, 1.0f);
                        } catch (...) {}
                    }
                    if (comma == std::string::npos)
                        break;
                    start = comma + 1;
                }
            }

            for (const auto& bar : algo->tabBars()) {
                if (pinnedOnly && !isTabBarPinned(algo->model(), bar))
                    continue;

                if (cullOffscreen) {
                    const double bx0 = (bar.barRect.x - mon->m_position.x + wsAnimOff.x) * monScale;
                    const double by0 = (bar.barRect.y - mon->m_position.y + wsAnimOff.y) * monScale;
                    const double bx1 = bx0 + bar.barRect.w * monScale;
                    const double by1 = by0 + bar.barRect.h * monScale;
                    if (bx1 < monViewPx.x - 4.0 || bx0 > monViewPx.width + 4.0 || by1 < monViewPx.y - 4.0 || by0 > monViewPx.height + 4.0)
                        continue;
                }

                for (const auto& seg : bar.segments) {
                    if (seg.rect.w <= 1.0 || seg.rect.h <= 1.0)
                        continue;

                    const double sx = (seg.rect.x - mon->m_position.x + wsAnimOff.x) * monScale;
                    const double sy = (seg.rect.y - mon->m_position.y + wsAnimOff.y) * monScale;
                    const double sw = seg.rect.w * monScale;
                    const double sh = seg.rect.h * monScale;

                    if (cullOffscreen && (sx + sw < monViewPx.x - 4.0 || sx > monViewPx.width + 4.0 || sy + sh < monViewPx.y - 4.0 || sy > monViewPx.height + 4.0))
                        continue;

                    const CBox segBoxPx{sx, sy, sw, sh};
                    if (floatingOccludersPx && !floatingOccludersPx->empty() && !floatingOccludersPx->copy().intersect(segBoxPx).empty())
                        continue;

                    bool urgent = false;
                    for (uint64_t wid : seg.subtreeWindowIds) {
                        if (auto it = winById.find(wid); it != winById.end() && (it->second->m_hints & Desktop::View::WINDOW_HINT_URGENT)) {
                            urgent = true;
                            break;
                        }
                    }

                    const size_t colorSlot = bar.tabDepth + seg.childIndex;
                    const bool   useAccent = (colorSlot >= 1 && !consecutiveAccents.empty());
                    const CHyprColor tabAccent = useAccent
                        ? consecutiveAccents[(colorSlot - 1) % consecutiveAccents.size()]
                        : cAct;
                    // Slightly soften opacity on nested inner tab bars (depth >= 1) while preserving active/focused/inactive contrast.
                    const float depthAlphaMul = (bar.tabDepth > 0) ? std::max(0.75f, 1.0f - 0.08f * sc<float>(bar.tabDepth)) : 1.0f;

                    CHyprColor fillCol   = useAccent ? tabAccent.modifyA(cAct.a * 0.42f * depthAlphaMul) : cIna;
                    CHyprColor borderCol = useAccent ? tabAccent.modifyA(cActBd.a * 0.45f * depthAlphaMul) : cInaBd;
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
                        if (monFocused) {
                            fillCol   = useAccent ? tabAccent.modifyA(cAct.a * depthAlphaMul) : cAct;
                            borderCol = useAccent ? tabAccent.modifyA(cActBd.a * depthAlphaMul) : cActBd;
                            textCol   = cActTxt;
                        } else {
                            fillCol   = useAccent ? tabAccent.modifyA(cAct.a * 0.65f * depthAlphaMul) : cAlt;
                            borderCol = useAccent ? tabAccent.modifyA(cActBd.a * 0.65f * depthAlphaMul) : cAltBd;
                            textCol   = cAltTxt;
                        }
                    } else if (seg.active) {
                        fillCol   = useAccent ? tabAccent.modifyA(cAct.a * 0.70f * depthAlphaMul) : cFoc;
                        borderCol = useAccent ? tabAccent.modifyA(cActBd.a * 0.72f * depthAlphaMul) : cFocBd;
                        textCol   = cFocTxt;
                    }

                    // Keep border width logical for CBorderPassElement (renderBorder multiplies by monScale once!)
                    // while insetting innerPx by the exact rendered pixel thickness borderSizeInPixels().
                    const int    maxBdLogical = std::max(0, sc<int>(std::floor(std::min(seg.rect.w, seg.rect.h) * 0.35)));
                    const int    bdLogical    = std::clamp(rawBdLogical, 0, maxBdLogical);
                    const double bdPx         = (bdLogical > 0) ? sc<double>(Render::borderSizeInPixels(bdLogical, sc<float>(monScale))) : 0.0;
                    const CBox   innerPx      = {sx + bdPx, sy + bdPx, std::max(1.0, sw - 2.0 * bdPx), std::max(1.0, sh - 2.0 * bdPx)};
                    const float  outerR       = sc<float>(std::min(radiusPx, std::min(sw, sh) * 0.5));
                    const float  innerR       = sc<float>(std::max(0.0, sc<double>(outerR) - bdPx * 0.5));

                    drawRoundedRectPx(ctx, innerPx, fillCol.modifyA(fillCol.a * opacityMul), innerR);

                    if (bdLogical > 0) {
                        CBorderPassElement::SBorderData bdata;
                        bdata.box           = innerPx;
                        bdata.grad1         = Config::CGradientValueData(borderCol);
                        bdata.a             = opacityMul;
                        bdata.round         = Math::SCornerRadii(innerR);
                        bdata.outerRound    = Math::SCornerRadii(outerR);
                        bdata.borderSize    = bdLogical;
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
                                const auto [drawW, drawH] = fitTexturePreservingAspect(tex, std::max(1.0, innerPx.width - 2.0 * textPadPx), innerPx.height);
                                const double tx           = textCenter ? (innerPx.x + (innerPx.width - drawW) * 0.5) : (innerPx.x + textPadPx);
                                const double ty           = innerPx.y + (innerPx.height - drawH) * 0.5;
                                drawTexturePx(ctx, tex, {tx, ty, drawW, drawH}, opacityMul);
                            }
                        }
                    }
                }
            }
        }

        // Visual indicators: top active-window indicator bar, selection highlight, trailmark corner dot, and pinned tab-bar z-order recovery.
        void renderVisualIndicators(Render::CRenderContext& ctx, const PHLMONITOR& mon) {
            if (!mon || SessionLock::mgr()->isSessionLocked())
                return;
            if (g_state.grid.active && g_state.grid.monitorId == mon->m_id)
                return;
            if (mon->m_activeSpecialWorkspace)
                return;

            const auto ws = mon->m_activeWorkspace;
            if (!ws || ws->type() == Workspace::eWorkspaceType::SPECIAL)
                return;
            if (presentedFullscreenModes(ws).internal == Fullscreen::FSMODE_FULLSCREEN)
                return;

            const double monScale = std::max(0.5, sc<double>(mon->m_scale));
            double       wsScale  = 1.0;
            Vector2D     wsTrans  = {0.0, 0.0};
            bool         zoomed   = false;
            if (auto it = g_state.workspaces.find(wsKey(ws)); it != g_state.workspaces.end()) {
                wsScale = sc<double>(it->second.curScale);
                wsTrans = it->second.curTranslate;
                zoomed  = (it->second.curScale < 0.999f || std::abs(wsTrans.x) > 0.5 || std::abs(wsTrans.y) > 0.5);
            }
            const Vector2D wsAnimOff = (!zoomed && ws->m_renderOffset) ? ws->m_renderOffset->value() : Vector2D{0.0, 0.0};
            const float    wsAlpha   = (!zoomed && ws->m_alpha) ? std::clamp(ws->m_alpha->value(), 0.0f, 1.0f) : 1.0f;
            if (wsAlpha <= 0.05f)
                return;

            const CRegion tiledOccludersPx = collectFloatingAndPinnedOccludersPx(mon, ws, wsScale, wsTrans, wsAnimOff, monScale, nullptr);

            // Keep pinned strip tab bars cleanly above focused unpinned tiled windows scrolling beneath them,
            // while remaining suppressed under floating/pinned windows.
            if (!zoomed) {
                if (auto* algo = findAlgoForWorkspace(ws); algo && !algo->model().isTreeMode() && !algo->tabBars().empty()) {
                    bool hasPinnedStrip = false;
                    for (const auto& strip : algo->model().strips) {
                        if (strip.pin != ePin::None) {
                            hasPinnedStrip = true;
                            break;
                        }
                    }
                    if (hasPinnedStrip)
                        renderWorkspaceTabBars(ctx, mon, ws, true, /*pinnedOnly=*/true, &tiledOccludersPx);
                }
            }

            if (g_state.cfg.showIndicators && !g_state.cfg.showIndicators->value())
                return;

            auto projectBoxPx = [&](const PHLWINDOW& w) -> CBox {
                const Vector2D pos = (w->position(Desktop::View::IGeometric::GEOMETRIC_CURRENT) - mon->m_position + wsAnimOff) * wsScale + wsTrans;
                const Vector2D sz  = w->size(Desktop::View::IGeometric::GEOMETRIC_CURRENT) * wsScale;
                return {pos.x * monScale, pos.y * monScale, sz.x * monScale, sz.y * monScale};
            };

            const CHyprColor indCol = g_state.cfg.indicatorColor ? CHyprColor(sc<uint64_t>(g_state.cfg.indicatorColor->value())) : CHyprColor(0.54f, 0.68f, 0.96f, 0.92f);
            const CHyprColor selCol = g_state.cfg.selectionColor ? CHyprColor(sc<uint64_t>(g_state.cfg.selectionColor->value())) : CHyprColor(0.78f, 0.58f, 0.96f, 0.95f);
            const CHyprColor mrkCol = g_state.cfg.trailmarkColor ? CHyprColor(sc<uint64_t>(g_state.cfg.trailmarkColor->value())) : CHyprColor(0.65f, 0.85f, 0.58f, 0.95f);

            // 1. Active-window top indicator bar (scrolling mode) & raised-group highlight frame (both scrolling and papyrus-tree).
            if (auto* algo = findAlgoForWorkspace(ws)) {
                if (!algo->model().isTreeMode()) {
                    const auto activeW = Desktop::focusState()->window();
                    if (activeW && !activeW->isFloating() && isWindowInWorkspace(activeW, ws)) {
                        const float winAlpha = std::clamp(activeW->presentation().alphaTotal(), 0.0f, 1.0f) * wsAlpha;
                        if (winAlpha > 0.05f) {
                            const CBox   b         = projectBoxPx(activeW);
                            const double thickness = std::max(2.5, 4.0 * monScale * std::max(0.5, wsScale));
                            const double inset     = std::min(b.width, b.height) * 0.18;
                            const double barW      = std::max(12.0, b.width - 2.0 * inset);
                            const CBox   bar       = {b.x + (b.width - barW) * 0.5, b.y + 2.0, barW, thickness};
                            drawClippedRoundedRectPx(ctx, bar, indCol.modifyA(indCol.a * winAlpha), sc<float>(thickness * 0.5), tiledOccludersPx);
                        }
                    }
                }

                if (const auto& raisedRect = algo->raisedNodeRect(); raisedRect.has_value()) {
                    const Vector2D pos = (Vector2D{raisedRect->x, raisedRect->y} - mon->m_position + wsAnimOff) * wsScale + wsTrans;
                    const Vector2D sz  = Vector2D{raisedRect->w, raisedRect->h} * wsScale;
                    const CBox     rb  = {pos.x * monScale, pos.y * monScale, sz.x * monScale, sz.y * monScale};
                    drawClippedBorderFramePx(ctx, rb, selCol.modifyA(0.95f * wsAlpha), std::max(2.5, 4.0 * monScale), tiledOccludersPx);
                }
            }

            // 2. Selection border frame & 3. Trailmark corner badge across visible windows on workspace.
            const bool hasSelection = !g_state.workflow.selection.empty();
            const bool hasTrail     = g_state.workflow.activeTrailSize() > 0;
            if (!hasSelection && !hasTrail)
                return;

            const CBox monBoundsPx = {0.0, 0.0, mon->m_transformedSize.x, mon->m_transformedSize.y};
            for (const auto& w : Desktop::windowState()->windows()) {
                if (!isWindowInWorkspace(w, ws))
                    continue;
                const uint64_t sid = w->metadata().stableID();
                const bool     sel = hasSelection && g_state.workflow.isSelected(sid);
                const bool     mrk = hasTrail && isWindowInActiveTrail(sid);
                if (!sel && !mrk)
                    continue;

                const float winAlpha = std::clamp(w->presentation().alphaTotal(), 0.0f, 1.0f) * wsAlpha;
                if (winAlpha <= 0.05f)
                    continue;

                const CBox b = projectBoxPx(w);
                if (b.x + b.width < monBoundsPx.x || b.x > monBoundsPx.width || b.y + b.height < monBoundsPx.y || b.y > monBoundsPx.height)
                    continue;

                const CRegion occluders =
                    w->isFloating() ? collectFloatingAndPinnedOccludersPx(mon, ws, wsScale, wsTrans, wsAnimOff, monScale, w) : tiledOccludersPx;

                if (sel)
                    drawClippedBorderFramePx(ctx, b, selCol.modifyA(selCol.a * winAlpha), std::max(2.0, 3.5 * monScale), occluders);

                if (mrk) {
                    const double dot = std::max(6.0, 10.0 * monScale * std::max(0.55, wsScale));
                    const double pad = std::max(4.0, 8.0 * monScale * std::max(0.55, wsScale));
                    drawClippedRoundedRectPx(ctx, {b.x + b.width - dot - pad, b.y + pad, dot, dot}, mrkCol.modifyA(mrkCol.a * winAlpha), sc<float>(dot * 0.5), occluders);
                }
            }
        }

        void renderJumpBadges(Render::CRenderContext& ctx, const PHLMONITOR& mon) {
            if (!g_state.jump.active || !mon || g_state.jump.monitorId != mon->m_id || SessionLock::mgr()->isSessionLocked())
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

        void sanitizeTransformedSubPass(Render::CRenderPass& subPass, bool isGridSnapshot) {
            // Drop shadows use unscaled range and call disableScissor(); pre-blur and renderer hints
            // are unsafe while rendering scaled previews. Keep CBackdropScopePassElement in Mode B
            // (single-workspace Overview) so live-blurred floating windows capture clean backdrops.
            subPass.removeAllOfType("CShadowPassElement");
            subPass.removeAllOfType("CPreBlurElement");
            if (isGridSnapshot)
                subPass.removeAllOfType("CBackdropScopePassElement");
            subPass.removeAllOfType("CRendererHintsPassElement");
        }

        // Custom EK_CUSTOM pass element for Mode B (Single-Workspace 2D Overview / scale_workspace).
        class CPapyrusOverviewPassElement : public IPassElement {
          public:
            CPapyrusOverviewPassElement(UP<Render::CRenderPass>&& subPass, Render::SRenderModifData modif, float scale, Vector2D translatePx) :
                m_subPass(std::move(subPass)), m_modif(std::move(modif)), m_scale(scale), m_translatePx(translatePx) {}

            std::vector<UP<IPassElement>> draw(Render::CRenderContext& ctx) override {
                const auto mon = ctx.m_data.pMonitor.lock();
                if (!m_subPass || !mon)
                    return {};

                const CRegion fullDamage{0.0, 0.0, std::ceil(mon->m_transformedSize.x), std::ceil(mon->m_transformedSize.y)};
                // Inverse-map monitor bounds through (scale, translate) so ElementRenderer's
                // `renderModif.applyToRegion(texDamage)` covers the entire physical output —
                // including off-screen strip windows zoomed into view with backdrop blur.
                const double invScale = 1.0 / std::max(0.05, sc<double>(m_scale));
                const double x0       = std::floor((0.0 - m_translatePx.x) * invScale) - 4.0;
                const double y0       = std::floor((0.0 - m_translatePx.y) * invScale) - 4.0;
                const double x1       = std::ceil((mon->m_transformedSize.x - m_translatePx.x) * invScale) + 4.0;
                const double y1       = std::ceil((mon->m_transformedSize.y - m_translatePx.y) * invScale) + 4.0;
                const CRegion subDamage{CBox{x0, y0, std::max(1.0, x1 - x0), std::max(1.0, y1 - y0)}};

                const auto dataGuard   = ctx.saveDrawState();
                const bool prevOv      = g_state.inOverviewPass;
                g_state.inOverviewPass = true;
                Render::CScopeGuard flagGuard([prevOv] { g_state.inOverviewPass = prevOv; });

                ctx.m_data.surface.reset();
                ctx.m_data.clipBox                    = {};
                ctx.m_data.damage                     = subDamage;
                ctx.m_data.finalDamage                = fullDamage;
                ctx.m_data.renderModif                = m_modif;
                ctx.m_data.noSimplify                 = true;
                ctx.m_data.renderingTransformedSource = true;

                m_subPass->render(ctx, subDamage);
                return {};
            }

            bool needsLiveBlur(Render::CRenderContext& ctx) override {
                return m_subPass && m_subPass->needsLiveBlur(ctx);
            }
            bool needsPrecomputeBlur(Render::CRenderContext& ctx) override {
                return m_subPass && m_subPass->needsPrecomputeBlur(ctx);
            }
            std::optional<CBox> boundingBox(Render::CRenderContext& ctx) override {
                if (const auto mon = ctx.m_data.pMonitor.lock()) {
                    const double s = std::max(0.5, sc<double>(mon->m_scale));
                    return CBox{{}, mon->m_transformedSize / s};
                }
                return std::nullopt;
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
            float                    m_scale = 1.0f;
            Vector2D                 m_translatePx;
        };

        // Custom EK_CUSTOM pass element for Mode A (Multi-Workspace Grid).
        // Renders each workspace card into a reused card-sized offscreen FBO when dirty, clearing fbDirty only after fb->alloc() succeeds.
        class CPapyrusGridTilePassElement : public IPassElement {
          public:
            CPapyrusGridTilePassElement(size_t tileIndex, PHLWORKSPACEREF tileWs, UP<Render::CRenderPass>&& subPass, CBox drawContentBoxPx, CBox sourceContentBoxPx, int fbW,
                                        int fbH, float tileScale, Vector2D tileTranslatePx, float roundPx, float alpha) :
                m_tileIndex(tileIndex), m_tileWs(std::move(tileWs)), m_subPass(std::move(subPass)), m_drawContentBoxPx(drawContentBoxPx),
                m_sourceContentBoxPx(sourceContentBoxPx), m_fbW(fbW), m_fbH(fbH), m_tileScale(tileScale), m_tileTranslatePx(tileTranslatePx), m_roundPx(roundPx), m_alpha(alpha) {}

            std::vector<UP<IPassElement>> draw(Render::CRenderContext& ctx) override {
                const auto mon = ctx.m_data.pMonitor.lock();
                if (!mon)
                    return {};

                const int maxDim = maxGridFramebufferDim();
                const int fbW    = std::clamp(m_fbW, 2, maxDim);
                const int fbH    = std::clamp(m_fbH, 2, maxDim);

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

                    // Mark tile clean only AFTER FBO allocation succeeded.
                    if (m_tileIndex < g_state.grid.tiles.size() && g_state.grid.tiles[m_tileIndex].workspace == m_tileWs) {
                        g_state.grid.tiles[m_tileIndex].fbDirty        = false;
                        g_state.grid.tiles[m_tileIndex].lastRenderTime = std::chrono::steady_clock::now();
                    }

                    const CRegion tileDamage{0.0, 0.0, sc<double>(fbW), sc<double>(fbH)};
                    {
                        const auto dataGuard  = ctx.saveDrawState();
                        const auto fbGuard    = Render::renderer()->bindTempFB(ctx, fb);
                        const bool prevGrid   = g_state.inGridSubpass;
                        g_state.inGridSubpass = true;
                        Render::CScopeGuard flagGuard([prevGrid] { g_state.inGridSubpass = prevGrid; });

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
            PHLWORKSPACEREF         m_tileWs;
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

        bool gridHasPendingDirtyTiles(const PHLMONITOR& mon) {
            if (!g_state.grid.active || !mon || g_state.grid.monitorId != mon->m_id)
                return false;
            if (g_state.grid.layoutDirty)
                return true;
            const DRMFormat fmt    = mon->useFP16() ? DRM_FORMAT_ABGR16161616F : DRM_FORMAT_ARGB8888;
            const double    monS   = std::max(0.5, sc<double>(mon->m_scale));
            const int       maxDim = (g_cachedMaxTextureSize > 0) ? g_cachedMaxTextureSize : 16384;
            for (size_t i = 0; i < g_state.grid.tiles.size(); ++i) {
                const auto& tile = g_state.grid.tiles[i];
                if (!tile.workspace.lock())
                    continue;
                if (tile.fbDirty)
                    return true;
                const int  fbW     = std::clamp(sc<int>(std::ceil(tile.contentBox.width * monS)), 2, maxDim);
                const int  fbH     = std::clamp(sc<int>(std::ceil(tile.contentBox.height * monS)), 2, maxDim);
                const bool fbValid = (i < g_state.gridTileFBs.size()) && g_state.gridTileFBs[i] && g_state.gridTileFBs[i]->isAllocated() &&
                    sc<int>(g_state.gridTileFBs[i]->m_size.x) == fbW && sc<int>(g_state.gridTileFBs[i]->m_size.y) == fbH && g_state.gridTileFBs[i]->m_drmFormat == fmt;
                if (!fbValid)
                    return true;
            }
            return false;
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

            const double      monScale  = std::max(0.5, sc<double>(pMonitor->m_scale));
            const double      gridScale = std::clamp(sc<double>(g_state.grid.curScale), 0.5, 1.0);
            const float       gridAlpha = std::clamp(g_state.grid.curAlpha, 0.0f, 1.0f);
            const Vector2D    monCtrPx  = {pMonitor->m_transformedSize.x * 0.5, pMonitor->m_transformedSize.y * 0.5};
            const DRMFormat   fmt       = pMonitor->useFP16() ? DRM_FORMAT_ABGR16161616F : DRM_FORMAT_ARGB8888;
            const int         maxDim    = maxGridFramebufferDim();
            const auto        now       = std::chrono::steady_clock::now();
            const CHyprColor  cardBg    = g_state.cfg.jumpBgColor ? CHyprColor(sc<uint64_t>(g_state.cfg.jumpBgColor->value())).modifyA(0.76f * gridAlpha) : CHyprColor(0.08f, 0.09f, 0.13f, 0.76f * gridAlpha);
            const CHyprColor  cardBd    = g_state.cfg.jumpBorderColor ? CHyprColor(sc<uint64_t>(g_state.cfg.jumpBorderColor->value())) : CHyprColor(0.45f, 0.72f, 0.98f, 0.90f);
            const CHyprColor  titleFg   = g_state.cfg.jumpFgColor ? CHyprColor(sc<uint64_t>(g_state.cfg.jumpFgColor->value())) : CHyprColor(0.95f, 0.96f, 0.98f, 0.95f);
            const std::string fontFam   = g_state.cfg.jumpFont ? g_state.cfg.jumpFont->value() : std::string("Sans");
            const int         titlePt   = std::max(10, sc<int>(std::round(13.0 * monScale)));
            const double      bdPx      = 2.0 * monScale;

            auto& pass = Render::IHyprRenderer::currentPass(ctx);

            // Release & shrink unused tile FBOs if workspace count dropped.
            if (g_state.gridTileFBs.size() > g_state.grid.tiles.size()) {
                for (size_t k = g_state.grid.tiles.size(); k < g_state.gridTileFBs.size(); ++k) {
                    if (g_state.gridTileFBs[k])
                        g_state.gridTileFBs[k]->release();
                }
                g_state.gridTileFBs.resize(g_state.grid.tiles.size());
            }

            // Stagger tile FBO re-renders: at most kMaxGridTilesPerTick (2) tiles per frame, prioritizing dirty/unallocated tiles.
            int  renderedThisFrame = 0;
            bool deferredDirtyTile = false;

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
                const int  fbW           = std::clamp(sc<int>(std::ceil(srcContentPx.width)), 2, maxDim);
                const int  fbH           = std::clamp(sc<int>(std::ceil(srcContentPx.height)), 2, maxDim);

                const float bdAlpha = (isActive ? 0.95f : (isHovered ? 0.75f : 0.30f)) * gridAlpha;
                drawRoundedRectPx(ctx, outPx, cardBd.modifyA(bdAlpha), sc<float>(12.0 * monScale * gridScale));
                drawRoundedRectPx(ctx, cardPx, cardBg, sc<float>(10.0 * monScale * gridScale));

                // Rasterize grid titles at target (un-animated) card width so textCache never churns during pop-in,
                // then scale by gridScale while preserving aspect ratio.
                const int targetMaxTitleW = sc<int>(std::floor(std::max(16.0, cardPxRaw.width - 24.0 * monScale)));
                if (auto titleTex = getCachedTextTexture(tile.title, titleFg, titlePt, fontFam, 600, targetMaxTitleW)) {
                    const double availTitleW  = std::max(1.0, cardPx.width - 24.0 * monScale * gridScale);
                    const double availTitleH  = std::max(1.0, kCardHeaderH * monScale * gridScale);
                    const auto [drawW, drawH] = fitTexturePreservingAspect(titleTex, availTitleW, availTitleH, gridScale);
                    const double tx           = cardPx.x + 12.0 * monScale * gridScale;
                    const double ty           = cardPx.y + (availTitleH - drawH) * 0.5;
                    drawTexturePx(ctx, titleTex, {tx, ty, drawW, drawH}, 0.95f * gridAlpha);
                }

                const bool fbValid = (i < g_state.gridTileFBs.size()) && g_state.gridTileFBs[i] && g_state.gridTileFBs[i]->isAllocated() &&
                    sc<int>(g_state.gridTileFBs[i]->m_size.x) == fbW && sc<int>(g_state.gridTileFBs[i]->m_size.y) == fbH && g_state.gridTileFBs[i]->m_drmFormat == fmt;
                const bool   mustRender = tile.fbDirty || !fbValid;
                const double ageSec     = (tile.lastRenderTime.time_since_epoch().count() != 0) ? std::chrono::duration<double>(now - tile.lastRenderTime).count() : 1.0;
                const bool   wantStale  = (!mustRender && ageSec >= kGridStaleRefreshSec);

                bool doRender = false;
                if (mustRender) {
                    if (renderedThisFrame < kMaxGridTilesPerTick) {
                        doRender = true;
                        ++renderedThisFrame;
                    } else {
                        deferredDirtyTile = true;
                    }
                } else if (wantStale && renderedThisFrame < kMaxGridTilesPerTick) {
                    doRender = true;
                    ++renderedThisFrame;
                }

                // Render each workspace using its own monitor's geometry and scale so cross-monitor HiDPI tiles match cleanly.
                const auto   wsMon       = ws->m_monitor.lock() ? ws->m_monitor.lock() : pMonitor;
                const double wsMonScale  = std::max(0.5, sc<double>(wsMon->m_scale));
                const float  fbTileScale = sc<float>(sc<double>(tile.scale) * (monScale / wsMonScale));

                UP<Render::CRenderPass> tileSubPass;
                if (doRender) {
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
                        if (origFs && presentedFullscreenWindow(ws)) {
                            origFs(thisptr, ctx, wsMon, ws, time, Render::eSceneMode::WORKSPACE_WINDOWS);
                        } else {
                            renderWorkspaceTabBars(ctx, wsMon, ws, false);
                            origNormal(thisptr, ctx, wsMon, ws, time, Render::eSceneMode::WORKSPACE_WINDOWS);
                        }
                    }
                    sanitizeTransformedSubPass(*tileSubPass, /*isGridSnapshot=*/true);
                }

                pass.add(makeUnique<CPapyrusGridTilePassElement>(i, tile.workspace, std::move(tileSubPass), drawContentPx, srcContentPx, fbW, fbH, fbTileScale,
                                                                 Vector2D{tile.translate.x * monScale, tile.translate.y * monScale}, sc<float>(8.0 * monScale * gridScale),
                                                                 gridAlpha));
            }

            if (deferredDirtyTile) {
                markMonitorDirty(pMonitor->m_id);
                pMonitor->scheduleFrame(Aquamarine::IOutput::AQ_SCHEDULE_CLIENT_UNKNOWN);
            }
        }

        void renderWorkspaceWithOptionalTransform(Render::IHyprRenderer* thisptr, Render::CRenderContext& ctx, PHLMONITOR pMonitor, PHLWORKSPACE pWorkspace,
                                                  const Time::steady_tp& time, Render::eSceneMode mode, OrigRenderWorkspaceWindowsFn orig) {
            if (!orig)
                return;

            if (!pMonitor || !pWorkspace) {
                orig(thisptr, ctx, pMonitor, pWorkspace, time, mode);
                return;
            }

            // Guard against recursive overview/grid re-entry.
            if (g_state.inGridSubpass || g_state.inOverviewPass) {
                orig(thisptr, ctx, pMonitor, pWorkspace, time, mode);
                return;
            }

            // Suppress Overview/Grid transforms when the session is locked.
            if (SessionLock::mgr()->isSessionLocked()) {
                renderWorkspaceTabBars(ctx, pMonitor, pWorkspace, mode == Render::eSceneMode::MONITOR);
                orig(thisptr, ctx, pMonitor, pWorkspace, time, mode);
                return;
            }

            // Render tab bars on special workspaces and WORKSPACE_WINDOWS captures too (without overview transform).
            if (mode != Render::eSceneMode::MONITOR || pWorkspace->type() == Workspace::eWorkspaceType::SPECIAL) {
                renderWorkspaceTabBars(ctx, pMonitor, pWorkspace, mode == Render::eSceneMode::MONITOR);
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
            auto it = g_state.workspaces.find(wsKey(pWorkspace));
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

            const double             monScale    = std::max(0.5, sc<double>(pMonitor->m_scale));
            const Vector2D           translatePx = {st.curTranslate.x * monScale, st.curTranslate.y * monScale};
            auto&                    pass        = Render::IHyprRenderer::currentPass(ctx);
            Render::SRenderModifData modif;
            modif.modifs.emplace_back(Render::SRenderModifData::RMOD_TYPE_SCALE, st.curScale);
            modif.modifs.emplace_back(Render::SRenderModifData::RMOD_TYPE_TRANSLATE, translatePx);

            auto subPass = makeUnique<Render::CRenderPass>();
            {
                // Keep `ctx.m_renderingSnapshot` false in Mode B so Hyprland preserves window blur
                // (kitty/translucent surfaces) inside single-workspace overview.
                auto redirect             = Render::IHyprRenderer::redirectPass(ctx, subPass.get());
                g_state.inOverviewPass    = true;
                g_state.overviewWorkspace = pWorkspace;
                Render::CScopeGuard guard([] {
                    g_state.inOverviewPass = false;
                    g_state.overviewWorkspace.reset();
                });

                renderWorkspaceTabBars(ctx, pMonitor, pWorkspace, false);
                orig(thisptr, ctx, pMonitor, pWorkspace, time, mode);
            }
            sanitizeTransformedSubPass(*subPass, /*isGridSnapshot=*/false);

            pass.add(makeUnique<CPapyrusOverviewPassElement>(std::move(subPass), std::move(modif), st.curScale, translatePx));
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

        // Hook 3: Per-window content scaling (`scale_content`) — configure client at goalSize / scale.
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

            if (Fullscreen::controller()->isFullscreen(w)) {
                if (g_state.windowScales.contains(w->metadata().stableID())) {
                    if (auto surf = w->wlSurface())
                        surf->m_fillIgnoreSmall = false;
                }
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

            // Match upstream WindowTarget.cpp monitor resolution: workspace monitor first, window monitor fallback.
            PHLMONITOR mon = w->m_workspace ? w->m_workspace->m_monitor.lock() : nullptr;
            if (!mon)
                mon = w->m_monitor.lock();

            const Vector2D scaledSize = computeScaledClientSize(goalSize, s);
            w->backend().configure(CBox{goalPos, scaledSize}, mon, force);
        }

        // Hook 4: Option A true `scale_content` UV handling — skip MISALIGNEDFSV1 + RATIO clamp/expand so GL stretches cleanly for s < 1 and s > 1.
        void hkCalculateUVForSurface(Render::IElementRenderer* thisptr, Render::CRenderContext& ctx, PHLWINDOW pWindow, SP<CWLSurfaceResource> pSurface, PHLMONITOR pMonitor,
                                     bool main, const Vector2D& projSize, const Vector2D& projSizeUnscaled, bool fixMisalignedFSV1) {
            auto orig = g_state.hkCalculateUVForSurface ? rc<OrigCalculateUVForSurfaceFn>(g_state.hkCalculateUVForSurface->m_original) : nullptr;
            if (!pWindow || std::abs(getContentScale(pWindow) - 1.0f) <= 0.001f) {
                if (orig)
                    orig(thisptr, ctx, pWindow, pSurface, pMonitor, main, projSize, projSizeUnscaled, fixMisalignedFSV1);
                return;
            }

            ctx.m_data.primarySurfaceUVTopLeft     = Vector2D(-1.0, -1.0);
            ctx.m_data.primarySurfaceUVBottomRight = Vector2D(-1.0, -1.0);

            if (pSurface && pSurface->m_current.viewport.hasSource) {
                const auto&  cur    = pSurface->m_current;
                const double scale  = std::max(1.0, sc<double>(cur.scale));
                Vector2D     domain = cur.bufferSize;
                if (sc<int>(cur.transform) % 2 == 1)
                    std::swap(domain.x, domain.y);
                domain = domain / scale;
                if (domain.x > 0.5 && domain.y > 0.5) {
                    const auto&    src = cur.viewport.source;
                    const Vector2D tl  = {std::clamp(src.x / domain.x, 0.0, 1.0), std::clamp(src.y / domain.y, 0.0, 1.0)};
                    const Vector2D br  = {std::clamp((src.x + src.width) / domain.x, 0.0, 1.0), std::clamp((src.y + src.height) / domain.y, 0.0, 1.0)};
                    if (br.x > tl.x && br.y > tl.y) {
                        ctx.m_data.primarySurfaceUVTopLeft     = tl;
                        ctx.m_data.primarySurfaceUVBottomRight = br;
                    }
                }
            }
        }

#if PAPYRUS_HAS_SURFACE_GEOMETRY
        // Hook 5: Scale subsurfaces proportionally with content-scaled main windows.
        Vector2D hkWindowSubsurfaceScale(PHLWINDOW window) {
            auto orig = g_state.hkWindowSubsurfaceScale ? rc<OrigWindowSubsurfaceScaleFn>(g_state.hkWindowSubsurfaceScale->m_original) : nullptr;
            if (window && std::abs(getContentScale(window) - 1.0f) > 0.001f) {
                const Vector2D curSize = window->size(Desktop::View::IGeometric::GEOMETRIC_CURRENT);
                const Vector2D repSize = window->backend().reportedSize();
                if (curSize.x > 1.0 && curSize.y > 1.0 && repSize.x > 1.0 && repSize.y > 1.0) {
                    const Vector2D ratio = {curSize.x / repSize.x, curSize.y / repSize.y};
                    if (std::isfinite(ratio.x) && std::isfinite(ratio.y) && ratio.x > 0.0 && ratio.y > 0.0)
                        return ratio;
                }
            }
            return orig ? orig(window) : Vector2D{1.0, 1.0};
        }
#endif

        // Hook 6: Forward partial surface commits of content-scaled main CWindow surfaces to full window damage.
#if PAPYRUS_HAS_OUTPUT_DAMAGE
        void hkDamageSurface(SP<CWLSurfaceResource> pSurface, double x, double y, double scale) {
#else
        void hkDamageSurface(Render::IHyprRenderer* thisptr, SP<CWLSurfaceResource> pSurface, double x, double y, double scale) {
#endif
            static bool inScaledDamage = false;
            auto        orig           = g_state.hkDamageSurface ? rc<OrigDamageSurfaceFn>(g_state.hkDamageSurface->m_original) : nullptr;

            if (!inScaledDamage && pSurface && !g_state.windowScales.empty()) {
                if (const auto hlSurf = Desktop::View::CWLSurface::fromResource(pSurface)) {
                    if (const auto view = hlSurf->view()) {
                        if (const auto w = Desktop::View::CWindow::fromView(view)) {
                            if (w->mapped() && pSurface == w->resource() && std::abs(getContentScale(w) - 1.0f) > 0.001f) {
                                inScaledDamage = true;
                                Render::CScopeGuard guard([] { inScaledDamage = false; });
                                Monitor::Damage::window(w);
                                return;
                            }
                        }
                    }
                }
            }

            if (orig)
#if PAPYRUS_HAS_OUTPUT_DAMAGE
                orig(pSurface, x, y, scale);
#else
                orig(thisptr, pSurface, x, y, scale);
#endif
        }

#if PAPYRUS_HAS_MONITOR_WINDOW_TX
        // Hook 7: Match scaled reportedSize() against round(goalSize / s) so window transactions commit without timeout.
        bool hkMatchesPendingResize(const Monitor::CMonitorWindowTransaction* thisptr, PHLWINDOW window) {
            auto orig = g_state.hkMatchesPendingResize ? rc<OrigMatchesPendingResizeFn>(g_state.hkMatchesPendingResize->m_original) : nullptr;
            if (orig && orig(thisptr, window))
                return true;
            if (!window)
                return false;
            const float s = getContentScale(window);
            if (std::abs(s - 1.0f) <= 0.001f)
                return false;

            const Vector2D goalSize = window->size(Desktop::View::IGeometric::GEOMETRIC_GOAL);
            if (goalSize.x <= 1.0 || goalSize.y <= 1.0)
                return false;
            const Vector2D expected = computeScaledClientSize(goalSize, s);
            const Vector2D reported = window->backend().reportedSize();
            return std::abs(reported.x - expected.x) <= 1.5 && std::abs(reported.y - expected.y) <= 1.5;
        }
#endif

        // Hook 8: Sanitize nested CTransformedWindowPassElement sub-passes during overview/grid playback.
        void hkDrawTransformedWindow(Render::IElementRenderer* thisptr, Render::CRenderContext& ctx, WP<CTransformedWindowPassElement> element, const CRegion& damage) {
            auto orig = g_state.hkDrawTransformedWindow ? rc<OrigDrawTransformedWindowFn>(g_state.hkDrawTransformedWindow->m_original) : nullptr;
            if (g_state.inOverviewPass || g_state.inGridSubpass) {
                if (auto elem = element.lock(); elem && elem->m_data.pass)
                    sanitizeTransformedSubPass(*elem->m_data.pass, /*isGridSnapshot=*/g_state.inGridSubpass);
            }
            if (orig)
                orig(thisptr, ctx, element, damage);
        }

#if PAPYRUS_HAS_OPENGL_HEADER
        // Hook 9a: Preserve aligned backdrop blur for wlSurface()->small() windows (e.g. Kitty) in Overview mode.
        // Hyprland's Renderer.cpp routes small blurred windows through CRectPassElement -> renderRectWithBlurInternal,
        // which otherwise clears renderModif and samples/draws blurredBG at untransformed 1.0x box coordinates.
        void hkRenderRectWithBlurInternal(Render::GL::CHyprOpenGLImpl* thisptr, Render::CRenderContext& ctx, const CBox& box, const CHyprColor& col,
                                          const Render::GL::CHyprOpenGLImpl::SRectRenderData& data) {
            auto orig = g_state.hkRenderRectWithBlur ? rc<OrigRenderRectWithBlurFn>(g_state.hkRenderRectWithBlur->m_original) : nullptr;
            if (!orig)
                return;
            if (!g_state.inOverviewPass || !ctx.m_data.renderModif.enabled) {
                orig(thisptr, ctx, box, col, data);
                return;
            }

            CBox transformedBox = box;
            ctx.m_data.renderModif.applyToBox(transformedBox);
            if (transformedBox.width <= 0.0 || transformedBox.height <= 0.0)
                return;

            auto modifiedData = data;
            if (modifiedData.blurPatternBox.has_value())
                ctx.m_data.renderModif.applyToBox(*modifiedData.blurPatternBox);

            CRegion screenDamage = ctx.m_data.finalDamage;
            if (ctx.m_data.clipBox.width != 0 && ctx.m_data.clipBox.height != 0)
                screenDamage.intersect(CBox{ctx.m_data.clipBox.x, ctx.m_data.clipBox.y, ctx.m_data.clipBox.width, ctx.m_data.clipBox.height});
            if (data.damage)
                modifiedData.damage = &screenDamage;

            const bool    prevModifEnabled = ctx.m_data.renderModif.enabled;
            const CRegion prevDamage       = ctx.m_data.damage;
            ctx.m_data.renderModif.enabled = false;
            ctx.m_data.damage              = screenDamage;
            Render::CScopeGuard guard([&ctx, prevModifEnabled, &prevDamage] {
                ctx.m_data.renderModif.enabled = prevModifEnabled;
                ctx.m_data.damage              = prevDamage;
            });

            orig(thisptr, ctx, transformedBox, col, modifiedData);
        }

        // Hook 9b: Preserve aligned backdrop blur for full-fit translucent surfaces in Overview mode.
        // Hyprland's renderTextureWithBlurInternal disables renderModif under new_optimizations, computes backdrop UVs
        // from untransformed box coordinates, and passes untransformed ctx.m_data.damage into the stencil pass.
        void hkRenderTextureWithBlurInternal(Render::GL::CHyprOpenGLImpl* thisptr, Render::CRenderContext& ctx, SP<Render::ITexture> tex, const CBox& box,
                                             const Render::GL::CHyprOpenGLImpl::STextureRenderData& data) {
            auto orig = g_state.hkRenderTextureWithBlur ? rc<OrigRenderTextureWithBlurFn>(g_state.hkRenderTextureWithBlur->m_original) : nullptr;
            if (!orig)
                return;
            if (!g_state.inOverviewPass || !ctx.m_data.renderModif.enabled) {
                orig(thisptr, ctx, std::move(tex), box, data);
                return;
            }

            CBox transformedBox = box;
            ctx.m_data.renderModif.applyToBox(transformedBox);
            if (transformedBox.width <= 0.0 || transformedBox.height <= 0.0)
                return;

            auto modifiedData = data;
            if (modifiedData.motionBlur.enabled) {
                ctx.m_data.renderModif.applyToBox(modifiedData.motionBlur.previous);
                ctx.m_data.renderModif.applyToBox(modifiedData.motionBlur.current);
            }

            const bool    prevModifEnabled = ctx.m_data.renderModif.enabled;
            const CRegion prevDamage       = ctx.m_data.damage;
            ctx.m_data.renderModif.enabled = false;
            ctx.m_data.damage              = data.damage ? *data.damage : ctx.m_data.finalDamage;
            Render::CScopeGuard guard([&ctx, prevModifEnabled, &prevDamage] {
                ctx.m_data.renderModif.enabled = prevModifEnabled;
                ctx.m_data.damage              = prevDamage;
            });

            orig(thisptr, ctx, std::move(tex), transformedBox, modifiedData);
        }
#endif

        bool stepVerticalScroll(const PHLMONITOR& mon) {
            auto& vs = g_state.vscroll;
            if (!vs.active || !mon || vs.monitorId != mon->m_id)
                return false;

            const auto ws = vs.ws.lock();
            if (!ws || mon->m_activeWorkspace != ws || mon->m_activeSpecialWorkspace || isMonitorInSpecialView(mon) || presentedFullscreenWindow(ws)) {
                resetVerticalScrollState();
                return false;
            }

            auto* algo = findAlgoForWorkspace(ws);
            if (!algo || algo->model().isTreeMode() || algo->model().transposed) {
                resetVerticalScrollState();
                return false;
            }

            const SRect area = algo->workAreaRect();
            if (area.h <= 1.0 || !algo->model().hasScrollableVerticalStack(area.h)) {
                resetVerticalScrollState();
                return false;
            }

            const auto   now = std::chrono::steady_clock::now();
            const double dt  = (vs.lastTick.time_since_epoch().count() == 0)
                ? (1.0 / std::max(30.0, sc<double>(mon->m_refreshRate)))
                : std::clamp(std::chrono::duration<double>(now - vs.lastTick).count(), 0.001, 0.05);
            vs.lastTick      = now;

            const double speedFrac = g_state.cfg.verticalScrollSpeed ? std::clamp(sc<double>(g_state.cfg.verticalScrollSpeed->value()), 0.15, 3.0) : 0.85;

            if (!compositorAnimationsEnabled()) {
                if (std::abs(vs.remTargetPx) > 0.5) {
                    algo->applyVerticalScrollDelta(vs.remTargetPx, /*allowWrap=*/false, /*instantWarp=*/true);
                    vs.remTargetPx = 0.0;
                }
                if (!vs.held) {
                    resetVerticalScrollState();
                    return false;
                }
                const double deltaPx = sc<double>(vs.dir) * speedFrac * area.h * dt;
                const auto   res     = algo->applyVerticalScrollDelta(deltaPx, /*allowWrap=*/false, /*instantWarp=*/true);
                if (res.hitEdge) {
                    vs.velocityPx  = 0.0;
                    vs.remTargetPx = 0.0;
                    return false;
                }
                mon->scheduleFrame(Aquamarine::IOutput::AQ_SCHEDULE_CLIENT_UNKNOWN);
                return true;
            }

            const double targetSpeed = sc<double>(vs.dir) * speedFrac * area.h;
            double       deltaPx     = 0.0;

            if (vs.held) {
                const double alpha = 1.0 - std::exp(-dt / 0.070);
                vs.velocityPx += (targetSpeed - vs.velocityPx) * alpha;
                deltaPx = vs.velocityPx * dt;

                if (vs.remTargetPx != 0.0 && ((vs.remTargetPx > 0.0) == (deltaPx > 0.0))) {
                    if (std::abs(deltaPx) >= std::abs(vs.remTargetPx))
                        vs.remTargetPx = 0.0;
                    else
                        vs.remTargetPx -= deltaPx;
                }
            } else {
                if (std::abs(vs.remTargetPx) > 0.5) {
                    const double frac = 1.0 - std::exp(-dt / 0.045);
                    deltaPx           = vs.remTargetPx * frac;
                    if (std::abs(deltaPx) < 0.75)
                        deltaPx = std::copysign(std::min(std::abs(vs.remTargetPx), 0.75), vs.remTargetPx);
                    vs.remTargetPx -= deltaPx;
                    vs.velocityPx = deltaPx / dt;
                    if (std::abs(vs.remTargetPx) <= 0.5) {
                        deltaPx += vs.remTargetPx;
                        vs.remTargetPx = 0.0;
                        vs.velocityPx  = 0.0;
                    }
                } else if (std::abs(vs.velocityPx) > 12.0) {
                    vs.velocityPx *= std::exp(-dt / 0.040);
                    deltaPx = vs.velocityPx * dt;
                } else {
                    resetVerticalScrollState();
                    return false;
                }
            }

            const auto res = algo->applyVerticalScrollDelta(deltaPx, /*allowWrap=*/false, /*instantWarp=*/true);
            if (res.hitEdge) {
                vs.velocityPx  = 0.0;
                vs.remTargetPx = 0.0;
                if (!vs.held)
                    resetVerticalScrollState();
                return false;
            }

            if (!vs.held && std::abs(vs.remTargetPx) <= 0.5 && std::abs(vs.velocityPx) <= 12.0) {
                resetVerticalScrollState();
                return false;
            }

            mon->scheduleFrame(Aquamarine::IOutput::AQ_SCHEDULE_CLIENT_UNKNOWN);
            return true;
        }

        bool stepOverviewAnimation(const PHLMONITOR& mon) {
            const auto   now          = std::chrono::steady_clock::now();
            const double refreshHz    = std::max(30.0, sc<double>(mon->m_refreshRate));
            const double minFirstStep = 0.5 / refreshHz;
            const double animSpeed    = g_state.cfg.animSpeed ? std::clamp(sc<double>(g_state.cfg.animSpeed->value()), 2.0, 100.0) : 24.0;
            const int    animDurMs    = g_state.cfg.animDurationMs ? g_state.cfg.animDurationMs->value() : 0;
            const bool   animOn       = compositorAnimationsEnabled();
            bool         anyAnimating = false;

            // Step Multi-Workspace Grid pop-in animation.
            if (g_state.grid.active && g_state.grid.monitorId == mon->m_id && g_state.grid.animating) {
                const double gridDur = OverviewAnim::resolveDurationSec(animDurMs, animSpeed, false, true);
                if (!animOn || gridDur <= 0.001) {
                    g_state.grid.curScale          = 1.0f;
                    g_state.grid.curAlpha          = 1.0f;
                    g_state.grid.animating         = false;
                    g_state.grid.firstFramePending = false;
                    markMonitorDirty(mon->m_id);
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
                    const double p = OverviewAnim::kCurveGridEnter.eval(u);
                    if (u >= 1.0) {
                        g_state.grid.curScale  = 1.0f;
                        g_state.grid.curAlpha  = 1.0f;
                        g_state.grid.animating = false;
                        markMonitorDirty(mon->m_id);
                    } else {
                        g_state.grid.curScale = sc<float>(0.94 + 0.06 * p);
                        g_state.grid.curAlpha = sc<float>(0.15 + 0.85 * p);
                        anyAnimating          = true;
                        mon->scheduleFrame(Aquamarine::IOutput::AQ_SCHEDULE_CLIENT_UNKNOWN);
                    }
                }
            }

            const auto activeWs = mon->m_activeWorkspace;

            // Safely iterate workspaces via wsRef.lock(), pruning expired weak refs and snapping inactive ones.
            std::vector<PHLWORKSPACEREF> staleKeys;
            for (auto& [wsRef, wsSt] : g_state.workspaces) {
                auto ws = wsRef.lock();
                if (!ws) {
                    staleKeys.push_back(wsRef);
                    continue;
                }
                if (ws == activeWs || !wsSt.animating)
                    continue;
                if (ws->m_monitor.lock() != mon)
                    continue;
                wsSt.curScale          = wsSt.targetScale;
                wsSt.curTranslate      = wsSt.targetTranslate;
                wsSt.animating         = false;
                wsSt.firstFramePending = false;
                if (!wsSt.overview && std::abs(wsSt.manualScale - 1.0f) <= 0.001f && std::abs(wsSt.curScale - 1.0f) <= 0.001f)
                    staleKeys.push_back(wsRef);
            }
            for (const auto& k : staleKeys)
                g_state.workspaces.erase(k);

            if (!activeWs || activeWs->type() == Workspace::eWorkspaceType::SPECIAL)
                return anyAnimating;

            auto it = g_state.workspaces.find(wsKey(activeWs));
            if (it == g_state.workspaces.end())
                return anyAnimating;

            auto&          st       = it->second;
            const float    prevTgtS = st.targetScale;
            const Vector2D prevTgtT = st.targetTranslate;
            computeWorkspaceTargetTransform(activeWs, mon, st);
            st.targetComputedThisFrame = true;

            // Smoothly retarget if goal window layout changed while Overview/Scale is active.
            const bool targetMoved = (std::abs(sc<double>(st.targetScale) - sc<double>(prevTgtS)) > 0.002) ||
                (std::abs(st.targetTranslate.x - prevTgtT.x) > 1.5) || (std::abs(st.targetTranslate.y - prevTgtT.y) > 1.5);
            if (targetMoved) {
                const bool exiting   = (!st.overview && std::abs(st.manualScale - 1.0f) <= 0.001f);
                st.startScale        = st.curScale;
                st.startTranslate    = st.curTranslate;
                st.animStart         = now;
                st.animExiting       = exiting;
                st.animDurationSec   = OverviewAnim::resolveDurationSec(animDurMs, animSpeed, exiting, false);
                st.firstFramePending = true;
                st.animating         = true;
            }

            if (!st.animating) {
                if (!st.overview && std::abs(st.manualScale - 1.0f) <= 0.001f && std::abs(st.curScale - 1.0f) <= 0.001f) {
                    g_state.workspaces.erase(it);
                    syncWorkspaceLayout(activeWs);
                    scheduleCleanupFrames(mon, 2);
                }
                return anyAnimating;
            }

            if (!animOn || st.animDurationSec <= 0.001) {
                st.curScale          = st.targetScale;
                st.curTranslate      = st.targetTranslate;
                st.animating         = false;
                st.firstFramePending = false;
                markMonitorDirty(mon->m_id);
                if (!st.overview && std::abs(st.manualScale - 1.0f) <= 0.001f && std::abs(st.curScale - 1.0f) <= 0.001f) {
                    g_state.workspaces.erase(it);
                    syncWorkspaceLayout(activeWs);
                    scheduleCleanupFrames(mon, 2);
                }
                return anyAnimating;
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
            const double p = (st.animExiting ? OverviewAnim::kCurveOverviewExit : OverviewAnim::kCurveOverviewEnter).eval(u);

            if (u >= 1.0 || (std::abs(sc<double>(st.targetScale) - sc<double>(st.curScale)) <= kScaleEpsilon &&
                             std::abs(st.targetTranslate.x - st.curTranslate.x) <= kTransEpsilon &&
                             std::abs(st.targetTranslate.y - st.curTranslate.y) <= kTransEpsilon)) {
                st.curScale     = st.targetScale;
                st.curTranslate = st.targetTranslate;
                st.animating    = false;
                markMonitorDirty(mon->m_id);

                if (!st.overview && std::abs(st.manualScale - 1.0f) <= 0.001f && std::abs(st.curScale - 1.0f) <= 0.001f) {
                    g_state.workspaces.erase(it);
                    syncWorkspaceLayout(activeWs);
                    scheduleCleanupFrames(mon, 2);
                }
                return anyAnimating;
            }

            st.curScale     = sc<float>(sc<double>(st.startScale) + (sc<double>(st.targetScale) - sc<double>(st.startScale)) * p);
            st.curTranslate = st.startTranslate + (st.targetTranslate - st.startTranslate) * p;
            mon->scheduleFrame(Aquamarine::IOutput::AQ_SCHEDULE_CLIENT_UNKNOWN);
            return true;
        }

        // Fires BEFORE direct_scanout, solitary bypass, shouldRenderMonitor, and beginRender.
        // VFR-friendly: only damages the full monitor when animating, dirty, cleaning up swapchain, or expanding incoming client damage.
        void onRenderPreChecksEvent(PHLMONITOR mon) {
            if (!mon || SessionLock::mgr()->isSessionLocked())
                return;

            const bool animating = stepOverviewAnimation(mon);
            (void)stepVerticalScroll(mon);

            bool dirty = false;
            if (auto dit = g_state.monitorDirty.find(mon->m_id); dit != g_state.monitorDirty.end() && dit->second) {
                dirty       = true;
                dit->second = false;
            }

            bool hasCleanup = false;
            if (auto cit = g_state.cleanupFrames.find(mon->m_id); cit != g_state.cleanupFrames.end() && cit->second > 0) {
                hasCleanup = true;
                --cit->second;
                if (cit->second > 0)
                    mon->scheduleFrame(Aquamarine::IOutput::AQ_SCHEDULE_CLIENT_UNKNOWN);
                else
                    g_state.cleanupFrames.erase(cit);
            }

            if (isMonitorInSpecialView(mon)) {
                mon->m_solitaryClient.reset();
                const bool pendingGridFbs = gridHasPendingDirtyTiles(mon);
                if (animating || dirty || hasCleanup || pendingGridFbs || mon->m_damage.hasChanged())
                    mon->m_damage.damageEntire();
                return;
            }

            if (hasCleanup) {
                mon->m_solitaryClient.reset();
                mon->m_damage.damageEntire();
            }
        }

        void onRenderStageEvent(Event::SRenderStageEvent ev) {
            if (ev.stage != RENDER_POST_WINDOWS || !ev.monitor || !ev.context.has_value())
                return;
            if (SessionLock::mgr()->isSessionLocked())
                return;
            renderVisualIndicators(ev.context->get(), ev.monitor);
            if (g_state.jump.active && g_state.jump.monitorId == ev.monitor->m_id)
                renderJumpBadges(ev.context->get(), ev.monitor);
        }

    } // namespace

    SWorkspaceBounds computeWorkspaceBoundsLocal(const PHLWORKSPACE& ws, const PHLMONITOR& mon) {
        SWorkspaceBounds out;
        if (!ws || !mon)
            return out;

        const auto fsWin = presentedFullscreenWindow(ws);

        double minX = std::numeric_limits<double>::max();
        double minY = std::numeric_limits<double>::max();
        double maxX = std::numeric_limits<double>::lowest();
        double maxY = std::numeric_limits<double>::lowest();

        for (const auto& w : Desktop::windowState()->windows()) {
            // Exclude WINDOW_STATE_PINNED from workspace overview/grid bounds.
            if (!isWindowPresentedInWorkspace(w, ws, fsWin, /*excludePinned=*/true))
                continue;
            const CBox     targetBox = windowTargetBoxGlobal(w);
            const Vector2D pos       = targetBox.pos() - mon->m_position;
            const Vector2D sz        = targetBox.size();
            if (sz.x <= 1.0 || sz.y <= 1.0)
                continue;
            const double bdr = (w == fsWin) ? 0.0 : std::max(0.0, windowBorderExtent(w));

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
                const CBox     targetBox = windowTargetBoxGlobal(active);
                const Vector2D pos       = targetBox.pos() - mon->m_position;
                anchor                   = pos + targetBox.size() * 0.5;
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
                    if (!w || !w->mapped() || windowOnSpecialWorkspace(w))
                        continue;
                    if (w->m_state & Desktop::View::WINDOW_STATE_PINNED)
                        continue;
                    if ((w->m_workspace == ws || windowPresentationWorkspace(w) == ws) && isWindowInActiveTrail(w->metadata().stableID())) {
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

            const auto wsMon  = list[idx]->m_monitor.lock() ? list[idx]->m_monitor.lock() : mon;
            const auto fsWin  = presentedFullscreenWindow(list[idx]);
            const auto bounds = computeWorkspaceBoundsLocal(list[idx], wsMon);
            if (bounds.valid) {
                const Vector2D bboxSize   = bounds.maxPt - bounds.minPt;
                const Vector2D bboxCenter = (bounds.minPt + bounds.maxPt) * 0.5;
                const Vector2D innerCtr   = tile.contentBox.pos() + tile.contentBox.size() * 0.5;
                const double   fitX       = tile.contentBox.width / std::max(1.0, bboxSize.x);
                const double   fitY       = tile.contentBox.height / std::max(1.0, bboxSize.y);
                const double   s          = std::clamp(std::min({1.0, fitX, fitY}), 0.05, 1.0);

                tile.scale     = sc<float>(s);
                tile.translate = innerCtr - bboxCenter * s;

                // Push tiled windows first, then floating windows last so reverse-iteration click hit-testing prioritizes floating windows (excluding pinned).
                for (int passIdx = 0; passIdx < 2; ++passIdx) {
                    const bool wantFloating = (passIdx == 1);
                    for (const auto& w : Desktop::windowState()->windows()) {
                        if (!w || w->isFloating() != wantFloating)
                            continue;
                        if (!isWindowPresentedInWorkspace(w, list[idx], fsWin, /*excludePinned=*/true))
                            continue;
                        const CBox     targetBox = windowTargetBoxGlobal(w);
                        const Vector2D pos       = targetBox.pos() - wsMon->m_position;
                        const Vector2D sz        = targetBox.size();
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
        const float prevStartS = st.startScale;
        const float prevTgtS   = st.targetScale;
        const bool  wasAnim    = st.animating;
        computeWorkspaceTargetTransform(ws, mon, st);

        const double animSpeed = g_state.cfg.animSpeed ? std::clamp(sc<double>(g_state.cfg.animSpeed->value()), 2.0, 100.0) : 24.0;
        const int    animDurMs = g_state.cfg.animDurationMs ? g_state.cfg.animDurationMs->value() : 0;
        double       durSec    = OverviewAnim::resolveDurationSec(animDurMs, animSpeed, exiting, false);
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
        if (g_state.grid.active)
            markMonitorDirty(g_state.grid.monitorId);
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
                        if (!w || !w->mapped() || windowOnSpecialWorkspace(w))
                            continue;
                        if (w->m_workspace != tileWs && windowPresentationWorkspace(w) != tileWs)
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

        const auto ws = mon->m_activeSpecialWorkspace ? mon->m_activeSpecialWorkspace : mon->m_activeWorkspace;
        if (!ws)
            return;

        double   scale     = 1.0;
        Vector2D translate = {0.0, 0.0};
        if (ws->type() != Workspace::eWorkspaceType::SPECIAL) {
            if (auto it = g_state.workspaces.find(wsKey(ws)); it != g_state.workspaces.end()) {
                scale     = sc<double>(it->second.curScale);
                translate = it->second.curTranslate;
            }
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
                    for (const auto& seg : bar.segments) {
                        auto w = findWindowByStableId(seg.windowId);
                        if (!w)
                            continue;
                        const Vector2D localCtr = Vector2D{seg.rect.x + seg.rect.w * 0.5, seg.rect.y + seg.rect.h * 0.5} - mon->m_position;
                        tabTargets.push_back({w, bar.groupNodeId, seg.childIndex, localCtr * scale + translate});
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

        const auto             fsWin       = presentedFullscreenWindow(ws);
        const bool             wsIsSpecial = (ws->type() == Workspace::eWorkspaceType::SPECIAL);
        std::vector<PHLWINDOW> wins;
        for (const auto& w : Desktop::windowState()->windows()) {
            if (g_state.jump.mode == eJumpMode::TRAILMARK) {
                if (!w || !w->mapped() || windowOnSpecialWorkspace(w) != wsIsSpecial)
                    continue;
                if (w->m_workspace != ws && windowPresentationWorkspace(w) != ws)
                    continue;
                if (!isWindowInActiveTrail(w->metadata().stableID()))
                    continue;
                wins.push_back(w);
                continue;
            }
            if (!isWindowPresentedInWorkspace(w, ws, fsWin, /*excludePinned=*/true))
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

        const auto ws = mon->m_activeSpecialWorkspace ? mon->m_activeSpecialWorkspace : mon->m_activeWorkspace;
        if (!ws)
            return;

        double   scale     = 1.0;
        Vector2D translate = {0.0, 0.0};
        if (ws->type() != Workspace::eWorkspaceType::SPECIAL) {
            if (auto it = g_state.workspaces.find(wsKey(ws)); it != g_state.workspaces.end()) {
                scale     = sc<double>(it->second.curScale);
                translate = it->second.curTranslate;
            }
        }

        auto* algo = findAlgoForWorkspace(ws);
        if (g_state.jump.mode == eJumpMode::TABS) {
            if (!algo)
                return;
            for (auto& t : g_state.jump.targets) {
                for (const auto& bar : algo->tabBars()) {
                    if (bar.groupNodeId != t.tabGroupNodeId)
                        continue;
                    for (const auto& seg : bar.segments) {
                        if (seg.childIndex == t.tabIndex) {
                            const Vector2D localCtr = Vector2D{seg.rect.x + seg.rect.w * 0.5, seg.rect.y + seg.rect.h * 0.5} - mon->m_position;
                            t.screenCenterLogical   = localCtr * scale + translate;
                            break;
                        }
                    }
                    break;
                }
            }
            return;
        }

        for (auto& t : g_state.jump.targets) {
            auto w = t.window.lock();
            if (!w)
                continue;
            if (w->isHidden() && algo) {
                const uint64_t sid      = w->metadata().stableID();
                bool           foundSeg = false;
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
        auto isCompilerClone = [](const std::string& demangled) -> bool {
            return demangled.contains(".isra.") || demangled.contains(".constprop.") || demangled.contains(".part.") || demangled.contains(".cold") ||
                demangled.contains("[clone ");
        };

        auto findExactHook = [&](const std::string& query, const std::string& desc, const auto& pred, bool required = true) -> void* {
            const auto                  allMatches = HyprlandAPI::findFunctionsByName(g_state.handle, query);
            std::vector<SFunctionMatch> filtered;
            for (const auto& m : allMatches) {
                if (!m.address || isCompilerClone(m.demangled))
                    continue;
                if (pred(m.demangled))
                    filtered.push_back(m);
            }
            if (filtered.size() != 1) {
                if (required) {
                    hyprLogger()->log(Log::ERR, "papyrus", "[papyrus] Failed exact hook lookup for '{}' (query='{}'): expected 1 match, found {}", desc, query, filtered.size());
                    for (const auto& m : filtered)
                        hyprLogger()->log(Log::ERR, "papyrus", "  candidate: {}", m.demangled);
                } else {
                    hyprLogger()->log(Log::WARN, "papyrus", "[papyrus] Optional hook lookup for '{}' (query='{}') found {} match(es); skipping", desc, query, filtered.size());
                }
                return nullptr;
            }
            return filtered.front().address;
        };

        void* addrRenderWsWins = findExactHook("renderWorkspaceWindows", "Render::IHyprRenderer::renderWorkspaceWindows(..., eSceneMode)", [](const std::string& d) {
            return d.starts_with("Render::IHyprRenderer::renderWorkspaceWindows(Render::CRenderContext&, "
                                 "Hyprutils::Memory::CSharedPointer<Monitor::CMonitor>, "
                                 "Hyprutils::Memory::CSharedPointer<Workspace::CHLWorkspace>, ") &&
                d.ends_with(", Render::eSceneMode)");
        });
        void* addrRenderWsWinsFs =
            findExactHook("renderWorkspaceWindowsFullscreen", "Render::IHyprRenderer::renderWorkspaceWindowsFullscreen(..., eSceneMode)", [](const std::string& d) {
                return d.starts_with("Render::IHyprRenderer::renderWorkspaceWindowsFullscreen(Render::CRenderContext&, "
                                     "Hyprutils::Memory::CSharedPointer<Monitor::CMonitor>, "
                                     "Hyprutils::Memory::CSharedPointer<Workspace::CHLWorkspace>, ") &&
                    d.ends_with(", Render::eSceneMode)");
            });
        void* addrShouldRender = findExactHook("shouldRenderWindowInScene", "Render::IHyprRenderer::shouldRenderWindowInScene", [](const std::string& d) {
            return d == "Render::IHyprRenderer::shouldRenderWindowInScene("
                        "Hyprutils::Memory::CSharedPointer<Desktop::View::CWindow>, "
                        "Hyprutils::Memory::CSharedPointer<Monitor::CMonitor>, "
                        "Hyprutils::Memory::CSharedPointer<Workspace::CHLWorkspace>, "
                        "Render::eSceneMode)";
        });
        void* addrSendWinSize = findExactHook("sendWindowSize", "Layout::CWindowTarget::sendWindowSize", [](const std::string& d) {
            return d == "Layout::CWindowTarget::sendWindowSize(bool)";
        });
        void* addrCalcUV = findExactHook("calculateUVForSurface", "Render::IElementRenderer::calculateUVForSurface", [](const std::string& d) {
            return d == "Render::IElementRenderer::calculateUVForSurface("
                        "Render::CRenderContext&, "
                        "Hyprutils::Memory::CSharedPointer<Desktop::View::CWindow>, "
                        "Hyprutils::Memory::CSharedPointer<CWLSurfaceResource>, "
                        "Hyprutils::Memory::CSharedPointer<Monitor::CMonitor>, "
                        "bool, Hyprutils::Math::Vector2D const&, Hyprutils::Math::Vector2D const&, bool)";
        });
#if PAPYRUS_HAS_SURFACE_GEOMETRY
        void* addrSubsurfScale = findExactHook("windowSubsurfaceScale", "Render::windowSubsurfaceScale", [](const std::string& d) {
            return d == "Render::windowSubsurfaceScale(Hyprutils::Memory::CSharedPointer<Desktop::View::CWindow>)";
        });
#endif
#if PAPYRUS_HAS_OUTPUT_DAMAGE
        void* addrDamageSurf = findExactHook("surface", "Monitor::Damage::surface", [](const std::string& d) {
            return d == "Monitor::Damage::surface(Hyprutils::Memory::CSharedPointer<CWLSurfaceResource>, double, double, double)";
        });
#else
        void* addrDamageSurf = findExactHook("damageSurface", "Render::IHyprRenderer::damageSurface", [](const std::string& d) {
            return d == "Render::IHyprRenderer::damageSurface(Hyprutils::Memory::CSharedPointer<CWLSurfaceResource>, double, double, double)";
        });
#endif
#if PAPYRUS_HAS_MONITOR_WINDOW_TX
        void* addrMatchesResize = findExactHook("matchesPendingResize", "Monitor::CMonitorWindowTransaction::matchesPendingResize", [](const std::string& d) {
            return d == "Monitor::CMonitorWindowTransaction::matchesPendingResize(Hyprutils::Memory::CSharedPointer<Desktop::View::CWindow>) const";
        });
#endif
        void* addrDrawTransformed = findExactHook("drawTransformedWindow", "Render::IElementRenderer::drawTransformedWindow", [](const std::string& d) {
            return d == "Render::IElementRenderer::drawTransformedWindow("
                        "Render::CRenderContext&, "
                        "Hyprutils::Memory::CWeakPointer<CTransformedWindowPassElement>, "
                        "Hyprutils::Math::CRegion const&)";
        });

        if (!addrRenderWsWins || !addrRenderWsWinsFs || !addrShouldRender || !addrSendWinSize || !addrCalcUV || !addrDamageSurf || !addrDrawTransformed
#if PAPYRUS_HAS_SURFACE_GEOMETRY
            || !addrSubsurfScale
#endif
#if PAPYRUS_HAS_MONITOR_WINDOW_TX
            || !addrMatchesResize
#endif
        )
            return false;

        auto attachHook = [](CFunctionHook*& slot, void* target, void* detour, const char* label) -> bool {
            slot = HyprlandAPI::createFunctionHook(g_state.handle, target, detour);
            if (!slot || !slot->hook()) {
                hyprLogger()->log(Log::ERR, "papyrus", "[papyrus] Failed to activate function hook '{}'", label);
                return false;
            }
            return true;
        };

        const bool ok = attachHook(g_state.hkRenderWorkspaceWindows, addrRenderWsWins, rc<void*>(&hkRenderWorkspaceWindows), "renderWorkspaceWindows") &&
            attachHook(g_state.hkRenderWorkspaceWindowsFullscreen, addrRenderWsWinsFs, rc<void*>(&hkRenderWorkspaceWindowsFullscreen), "renderWorkspaceWindowsFullscreen") &&
            attachHook(g_state.hkShouldRenderWindow, addrShouldRender, rc<void*>(&hkShouldRenderWindowInScene), "shouldRenderWindowInScene") &&
            attachHook(g_state.hkSendWindowSize, addrSendWinSize, rc<void*>(&hkSendWindowSize), "sendWindowSize") &&
            attachHook(g_state.hkCalculateUVForSurface, addrCalcUV, rc<void*>(&hkCalculateUVForSurface), "calculateUVForSurface") &&
#if PAPYRUS_HAS_SURFACE_GEOMETRY
            attachHook(g_state.hkWindowSubsurfaceScale, addrSubsurfScale, rc<void*>(&hkWindowSubsurfaceScale), "windowSubsurfaceScale") &&
#endif
            attachHook(g_state.hkDamageSurface, addrDamageSurf, rc<void*>(&hkDamageSurface), "damageSurface") &&
#if PAPYRUS_HAS_MONITOR_WINDOW_TX
            attachHook(g_state.hkMatchesPendingResize, addrMatchesResize, rc<void*>(&hkMatchesPendingResize), "matchesPendingResize") &&
#endif
            attachHook(g_state.hkDrawTransformedWindow, addrDrawTransformed, rc<void*>(&hkDrawTransformedWindow), "drawTransformedWindow");
        if (!ok) {
            removeRenderHooks();
            return false;
        }

#if PAPYRUS_HAS_OPENGL_HEADER
        if (void* addrRectBlur = findExactHook(
                "renderRectWithBlurInternal", "Render::GL::CHyprOpenGLImpl::renderRectWithBlurInternal",
                [](const std::string& d) {
                    return d == "Render::GL::CHyprOpenGLImpl::renderRectWithBlurInternal("
                                "Render::CRenderContext&, Hyprutils::Math::CBox const&, CHyprColor const&, "
                                "Render::GL::CHyprOpenGLImpl::SRectRenderData const&)";
                },
                /*required=*/false)) {
            if (!attachHook(g_state.hkRenderRectWithBlur, addrRectBlur, rc<void*>(&hkRenderRectWithBlurInternal), "renderRectWithBlurInternal")) {
                removeRenderHooks();
                return false;
            }
        }
        if (void* addrTexBlur = findExactHook(
                "renderTextureWithBlurInternal", "Render::GL::CHyprOpenGLImpl::renderTextureWithBlurInternal",
                [](const std::string& d) {
                    return d == "Render::GL::CHyprOpenGLImpl::renderTextureWithBlurInternal("
                                "Render::CRenderContext&, Hyprutils::Memory::CSharedPointer<Render::ITexture>, "
                                "Hyprutils::Math::CBox const&, Render::GL::CHyprOpenGLImpl::STextureRenderData const&)";
                },
                /*required=*/false)) {
            if (!attachHook(g_state.hkRenderTextureWithBlur, addrTexBlur, rc<void*>(&hkRenderTextureWithBlurInternal), "renderTextureWithBlurInternal")) {
                removeRenderHooks();
                return false;
            }
        }
#endif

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
        g_state.clearTextCache();
        releaseGridFramebuffers();
        g_cachedMaxTextureSize = 0;

        auto unhook = [](CFunctionHook*& h) {
            if (h) {
                HyprlandAPI::removeFunctionHook(g_state.handle, h);
                h = nullptr;
            }
        };
        unhook(g_state.hkRenderTextureWithBlur);
        unhook(g_state.hkRenderRectWithBlur);
        unhook(g_state.hkDrawTransformedWindow);
        unhook(g_state.hkMatchesPendingResize);
        unhook(g_state.hkDamageSurface);
        unhook(g_state.hkWindowSubsurfaceScale);
        unhook(g_state.hkCalculateUVForSurface);
        unhook(g_state.hkSendWindowSize);
        unhook(g_state.hkShouldRenderWindow);
        unhook(g_state.hkRenderWorkspaceWindowsFullscreen);
        unhook(g_state.hkRenderWorkspaceWindows);
    }

} // namespace Papyrus
