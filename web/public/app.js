"use strict";

/**
 * hizardry 2D GUI Frontend Controller
 * - WebSocket client to web/server.js -> hizardry-exe --ui-bridge
 * - Supports 3 input modes seamlessly: Mouse Click, Cursor Menu (↑↓+Enter), Direct Key
 * - Respects ScenarioCapabilities (auto-locks to CUI view for CUI-only scenarios, with optional 2D preview)
 */
(function () {
  const $ = (id) => document.getElementById(id);

  const state = {
    ws: null,
    connected: false,
    frame: null,
    cursorIndex: 0,
    waitTimer: null,
    preview2d: false,
    currentScenarioPath: null,
    scenarios: [],
    inFlight: false,
    pendingSkip: null,
    pendingAction: null,
    pendingPhraseKeys: [],
    lastSceneY: 0,
    inTitle: false,
    titleInfo: null,
    titleOptions: [],
    titleCursor: 0,
    titleConfirmMode: null,
    lastMazeMessage: ""
  };

  // DOM References
  const elScenarioBadge = $("scenarioBadge");
  const elCapBadge = $("capabilityBadge");
  const elConnStatus = $("connStatus");
  const elSelUi = $("selUiMode");
  const elSelInput = $("selInputMode");
  const elSelLang = $("selLang");
  const elPreview2dWrap = $("preview2dWrap");
  const elChkPreview2d = $("chkPreview2d");
  const elBtnMute = $("btnMute");
  const elVolBgm = $("volBgm");
  const elBtnSave = $("btnSave");
  const elBtnTitle = $("btnTitle");

  const elGuiWorkspace = $("guiWorkspace");
  const elCuiWorkspace = $("cuiWorkspace");
  const elCuiNotice = $("cuiNoticeBanner");
  const elCuiTerminal = $("cuiTerminal");
  const elCuiMenuStrip = $("cuiMenuStrip");
  const elCuiPhraseForm = $("cuiPhraseForm");
  const elCuiPhraseInput = $("cuiPhraseInput");

  const elPlaceLabel = $("placeLabel");
  const elFloorLabel = $("floorLabel");
  const elViewportPanel = document.querySelector(".viewport-panel");
  const elStageFrame = document.querySelector(".stage-frame");
  const elBgImage = $("bgImage");
  const elMazeCanvas = $("mazeCanvas");
  const elMaze3dCanvas = $("maze3dCanvas");
  const elHud3dBadges = $("hud3dBadges");
  const elMazeFocusVeil = $("mazeFocusVeil");
  const elBattleLayer = $("battleLayer");
  const elEnemyRosterBox = $("enemyRosterBox");
  const elPicImg = $("picImgOverlay");
  const elPicAscii = $("picAsciiOverlay");
  const elFlashBanner = $("flashBanner");
  const elStatusOverlay = $("statusOverlay");
  const elMapOverlay = $("mapOverlay");
  const elMapOverlayTitle = $("mapOverlayTitle");
  const elFullMapCanvas = $("fullMapCanvas");

  const MAZE_NAV_COMMANDS = [
    { key: "w", labelJpn: "前進", labelEng: "Forward", accent: "menu-item-primary" },
    { key: "k", labelJpn: "扉を開ける / 蹴る", labelEng: "Open / Kick Door", accent: "menu-item-accent" },
    { key: "a", labelJpn: "左を向く", labelEng: "Turn Left" },
    { key: "d", labelJpn: "右を向く", labelEng: "Turn Right" },
    { key: "c", labelJpn: "キャンプ", labelEng: "Camp" },
    { key: "i", labelJpn: "調べる", labelEng: "Inspect" },
    { key: "m", labelJpn: "マップ切替", labelEng: "Minimap" },
    { key: "q", labelJpn: "中断", labelEng: "Suspend" }
  ];

  const elMinimapBox = $("minimapBox");
  const elMinimapCanvas = $("minimapCanvas");
  const elCompassBadge = $("compassBadge");
  const elMessageBox = $("messageBox");
  const elMessageContent = $("messageContent");
  const elCommandRaw = $("commandRawText");
  const elMenuList = $("menuList");
  const elPhraseForm = $("phraseForm");
  const elPhraseInput = $("phraseInput");
  const elConfirmBar = $("confirmBar");
  const elBtnConfirm = $("btnConfirm");
  const elInputHint = $("inputHint");
  const elPartyGrid = $("partyGrid");

  const elModal = $("scenarioModal");
  const elScenarioList = $("scenarioList");
  const elTitleOverlay = $("titleOverlay");
  const elTitleScenarioName = $("titleScenarioName");
  const elTitleMenu = $("titleMenu");
  const elTitleConfirmBox = $("titleConfirmBox");
  const elTitleConfirmText = $("titleConfirmText");
  const elBtnTitleYes = $("btnTitleYes");
  const elBtnTitleNo = $("btnTitleNo");

  // ========================================================================
  // WebSocket Connection
  // ========================================================================

  function setConn(kind, title) {
    elConnStatus.className = `conn-dot conn-${kind}`;
    elConnStatus.title = title;
  }

  function wsSend(obj) {
    if (!state.ws || state.ws.readyState !== WebSocket.OPEN) return;
    state.ws.send(JSON.stringify(obj));
  }

  function clearWaitTimer() {
    if (state.waitTimer) {
      clearTimeout(state.waitTimer);
      state.waitTimer = null;
    }
  }

  function isFreeMazeFrame(frame) {
    if (!frame) return false;
    const ev = frame.event || {};
    const disp = ev.display || {};
    const pName = (frame.world && frame.world.place && frame.world.place.name) || "";
    const opts = getEnabledMenuOptions(frame);
    return pName === "InMaze" && opts.length === 0 && !disp.messageBox && !disp.needPhrase && ev.type !== "ShowMap";
  }

  function sendGameInput(key, raw = undefined, opts = {}) {
    const isClock = (key === "CLOCK" && !raw);
    if (!state.connected) return;
    if (state.inFlight) {
      // Never stack CLOCK ticks
      if (isClock) return;
      const frame = state.frame;
      const itype = frame && frame.event && frame.event.inputType;
      const freeMaze = isFreeMazeFrame(frame);
      if (itype && itype.kind === "wait_clock") {
        if (!itype.skippable) return;
        if (freeMaze) {
          // During maze move/turn/wall-bump ("Ouch!!"), preserve the exact next maze command!
          state.pendingAction = { key, raw, onlyInFreeMaze: true };
          state.pendingSkip = null;
        } else {
          // During NPC/battle typewriter, defer a single skip (discarded if page already finished)
          state.pendingSkip = { key, raw };
        }
        return;
      }
      // Single-key command/maze type-ahead (1-slot buffer for CUI-grade crisp responsiveness)
      // Also accumulate multi-key phrase type-ahead so fast direct typing (e.g. "dios" without '/')
      // never drops characters while the first letter is in flight to the bridge!
      if (!freeMaze && state.pendingPhraseKeys.length < 48) {
        if (!opts.isRepeat || (typeof key === "string" && key.length === 1)) {
          state.pendingPhraseKeys.push(key);
        }
      }
      if (!opts.isRepeat || freeMaze) {
        state.pendingAction = { key, raw, onlyInFreeMaze: freeMaze };
      }
      return;
    }
    clearWaitTimer();
    if (!isClock) {
      state.pendingAction = null;
      state.pendingSkip = null;
      state.pendingPhraseKeys = [];
    }
    state.inFlight = true;
    wsSend({ type: "input", key, raw });
  }

  function openTitleForScenario(scenarioPath, remember = false) {
    clearWaitTimer();
    state.inFlight = false;
    state.pendingSkip = null;
    state.pendingAction = null;
    state.pendingPhraseKeys = [];
    state.frame = null;
    state.inTitle = true;
    state.titleInfo = null;
    state.titleOptions = [];
    state.titleCursor = 0;
    state.titleConfirmMode = null;
    state.currentScenarioPath = scenarioPath;
    if (window.HizardryMaze3D) window.HizardryMaze3D.stop();
    resetVisualEffects();

    elGuiWorkspace.classList.remove("hidden");
    elCuiWorkspace.classList.add("hidden");
    elTitleOverlay.classList.remove("hidden");
    elTitleConfirmBox.classList.add("hidden");
    elTitleMenu.classList.remove("hidden");
    elTitleScenarioName.textContent = "Loading...";
    elTitleMenu.innerHTML = "";
    elPlaceLabel.textContent = "タイトル";
    elFloorLabel.textContent = "";
    elBtnSave.disabled = true;
    elMessageContent.textContent = "タイトルメニューから開始方法を選んでください。";
    elMenuList.innerHTML = "";
    elMenuList.classList.remove("menu-list-grid");
    elEnemyRosterBox.classList.add("hidden");
    elBattleLayer.classList.add("hidden");
    elBgImage.classList.add("hidden");
    elMazeCanvas.classList.add("hidden");
    elMaze3dCanvas.classList.add("hidden");
    elHud3dBadges.classList.add("hidden");
    elPicImg.classList.add("hidden");
    elPicAscii.classList.add("hidden");
    elFlashBanner.classList.add("hidden");
    elStatusOverlay.classList.add("hidden");
    elMapOverlay.classList.add("hidden");
    if (elMinimapBox) elMinimapBox.classList.add("hidden");
    if (elMazeFocusVeil) elMazeFocusVeil.classList.remove("active");
    if (elMessageBox) elMessageBox.classList.remove("msg-attention", "msg-flash");
    state.lastMazeMessage = "";
    elCommandRaw.classList.add("hidden");
    elPhraseForm.classList.add("hidden");
    elConfirmBar.classList.add("hidden");
    renderPartyBar([]);

    wsSend({ type: "check_saves", scenarioPath, remember });
  }

  function renderTitleScreen(info) {
    state.titleInfo = info;
    state.titleConfirmMode = null;
    elTitleConfirmBox.classList.add("hidden");
    elTitleMenu.classList.remove("hidden");

    const scName = info.scenarioName || "Hizardry";
    elScenarioBadge.textContent = scName;
    elTitleScenarioName.textContent = scName;
    const uiList = (info.capabilities && info.capabilities.supportedUIModes) || ["cui"];
    elCapBadge.textContent = `UI: ${uiList.join("/")}`;

    if (window.HizardryAudio && info.titleBgmPath) {
      window.HizardryAudio.applyFrameAudio(
        { bgm: { path: info.titleBgmPath, loop: true }, se: null },
        { switchBGM: true, switchSE: true }
      );
    }

    const opts = [];
    if (info.canResume) {
      opts.push({ key: "r", mode: "resume", label: "Resume Game（前回の続きから）" });
    }
    if (info.canLoad) {
      opts.push({ key: "l", mode: "load", label: "Load Game（オートセーブから）" });
    }
    opts.push({ key: "n", mode: "new", label: "New Game（はじめから）" });
    opts.push({ key: "s", mode: "select", label: "Select Scenario（シナリオ切替）" });
    state.titleOptions = opts;
    state.titleCursor = 0;

    elTitleMenu.innerHTML = "";
    opts.forEach((opt, i) => {
      const btn = document.createElement("button");
      btn.type = "button";
      btn.className = "menu-item" + (i === 0 ? " menu-selected" : "");
      btn.dataset.tidx = String(i);
      btn.innerHTML = `<span class="menu-key">${opt.key.toUpperCase()}</span><span class="menu-label">${escapeHtml(opt.label)}</span>`;
      btn.addEventListener("mouseenter", () => {
        state.titleCursor = i;
        refreshTitleCursor();
      });
      btn.addEventListener("click", () => chooseTitleOption(opt.mode));
      elTitleMenu.appendChild(btn);
    });
  }

  function refreshTitleCursor() {
    elTitleMenu.querySelectorAll(".menu-item").forEach((el) => {
      const i = parseInt(el.dataset.tidx, 10);
      el.classList.toggle("menu-selected", i === state.titleCursor);
    });
  }

  function chooseTitleOption(mode) {
    const info = state.titleInfo || {};
    if (mode === "select") {
      openScenarioModal();
      return;
    }
    if (mode === "resume") {
      startScenario(state.currentScenarioPath, "resume");
      return;
    }
    if (mode === "load") {
      if (info.canResume) {
        state.titleConfirmMode = "load";
        elTitleConfirmText.textContent = "オートセーブのデータを読み込むと、継続データは失われます。\nよろしいですか？ (Y / N)";
        elTitleMenu.classList.add("hidden");
        elTitleConfirmBox.classList.remove("hidden");
      } else {
        startScenario(state.currentScenarioPath, "load");
      }
      return;
    }
    if (mode === "new") {
      if (info.canLoad) {
        state.titleConfirmMode = "new";
        elTitleConfirmText.textContent = "新規ゲームを開始すると、オートセーブのデータは失われます。\n(スロット1～9にバックアップしているデータは残ります)\nよろしいですか？ (Y / N)";
        elTitleMenu.classList.add("hidden");
        elTitleConfirmBox.classList.remove("hidden");
      } else {
        startScenario(state.currentScenarioPath, "new");
      }
    }
  }

  function cancelTitleConfirm() {
    state.titleConfirmMode = null;
    elTitleConfirmBox.classList.add("hidden");
    elTitleMenu.classList.remove("hidden");
  }

  function startScenario(scenarioPath, startMode = "new", playtest = undefined) {
    clearWaitTimer();
    state.inFlight = false;
    state.pendingSkip = null;
    state.pendingAction = null;
    state.pendingPhraseKeys = [];
    state.inTitle = false;
    state.titleConfirmMode = null;
    elTitleOverlay.classList.add("hidden");
    if (window.HizardryMaze3D) window.HizardryMaze3D.stop();
    state.currentScenarioPath = scenarioPath;
    state.preview2d = false;
    elChkPreview2d.checked = false;
    const clientUIs = (window.HizardryMaze3D && window.HizardryMaze3D.isSupported())
      ? ["cui", "gui2d", "gui3d"]
      : ["cui", "gui2d"];
    wsSend({
      type: "start",
      scenarioPath,
      clientUIModes: clientUIs,
      clientInputModes: ["direct_key", "cursor_menu"],
      preferredUI: elSelUi.value,
      preferredInput: elSelInput.value,
      language: elSelLang.value,
      startMode,
      playtest
    });
  }

  function connect() {
    setConn("wait", "接続中...");
    const proto = location.protocol === "https:" ? "wss:" : "ws:";
    const ws = new WebSocket(`${proto}//${location.host}/ws`);
    state.ws = ws;

    ws.onopen = async () => {
      state.connected = true;
      setConn("ok", "ブリッジ接続済み");
      try {
        const resp = await fetch("/api/scenarios");
        const data = await resp.json();
        state.scenarios = data.scenarios || [];
        const urlParams = new URLSearchParams(location.search);
        const urlScenario = urlParams.get("scenario");
        const lastScenario = data.lastScenario && state.scenarios.some((s) => s.path === data.lastScenario)
          ? data.lastScenario
          : null;
        const initial = urlScenario
          ? urlScenario
          : (lastScenario
            ? lastScenario
            : (data.defaultScenario !== null && data.defaultScenario !== undefined
              ? data.defaultScenario
              : (state.scenarios.find((s) => s.uiModes && s.uiModes.includes("gui2d"))?.path ?? null)));
        if (urlParams.get("playtest") === "1" && initial) {
          const flags = {};
          const rawFlags = urlParams.get("flags") || "";
          for (const part of rawFlags.split(",")) {
            const [k, v] = part.split(":");
            if (k && v !== undefined && /^\d+$/.test(k) && /^-?\d+$/.test(v)) {
              flags[k] = parseInt(v, 10);
            }
          }
          startScenario(initial, "new", {
            x: parseInt(urlParams.get("x") || "0", 10),
            y: parseInt(urlParams.get("y") || "0", 10),
            z: parseInt(urlParams.get("z") || "0", 10),
            direction: (urlParams.get("dir") || "N").toUpperCase(),
            flags
          });
        } else {
          openTitleForScenario(initial);
        }
      } catch {
        openTitleForScenario(null);
      }
    };

    ws.onmessage = (ev) => {
      let msg;
      try { msg = JSON.parse(ev.data); } catch { return; }
      if (msg.type === "save_status" && msg.info) {
        renderTitleScreen(msg.info);
      } else if (msg.type === "ai_thinking") {
        const isEng = String(msg.language || "JPN").toUpperCase().startsWith("EN");
        const npcNm = msg.npcName || "NPC";
        const thinkTxt = isEng ? `${npcNm} is thinking...` : `${npcNm}は考えている...`;
        elMessageContent.textContent = thinkTxt;
        elPhraseForm.classList.add("hidden");
        elConfirmBar.classList.add("hidden");
        elMenuList.innerHTML = "";
        if (elCuiTerminal && !elCuiWorkspace.classList.contains("hidden")) {
          elCuiPhraseForm.classList.add("hidden");
          elCuiTerminal.textContent = (elCuiTerminal.textContent || "") + `\n\n  ${thinkTxt}`;
        }
      } else if (msg.type === "frame" && msg.frame) {
        state.inFlight = false;
        if (msg.frame.exited) {
          openTitleForScenario(state.currentScenarioPath);
          return;
        }
        renderFrame(msg.frame);
      } else if (msg.type === "error") {
        state.inFlight = false;
        state.pendingSkip = null;
        state.pendingAction = null;
        elMessageContent.textContent = `[Bridge Error] ${msg.message}`;
      }
    };

    ws.onclose = () => {
      state.connected = false;
      state.inFlight = false;
      state.pendingSkip = false;
      setConn("err", "切断されました（再接続中...）");
      clearWaitTimer();
      setTimeout(connect, 1800);
    };

    ws.onerror = () => {
      setConn("err", "接続エラー");
    };
  }

  // ========================================================================
  // Frame Rendering
  // ========================================================================

  const PLACE_LABELS = {
    InCastle: "城下町 (Castle)",
    Tavern: "酒場 (Tavern)",
    Inn: "冒険者の宿 (Inn)",
    TradingPost: "商店 (Trading Post)",
    Temple: "寺院 (Temple)",
    InEdgeOfTown: "町外れ (Edge of Town)",
    TrainingGrounds: "訓練場 (Training Grounds)",
    EnteringMaze: "迷宮へ...",
    InMaze: "迷宮探索",
    InBattle: "戦闘中！",
    FindTreasureChest: "宝箱発見",
    Camping: "キャンプ",
    TotalAnnihilation: "全滅"
  };

  function getEnabledMenuOptions(frame) {
    const d = frame && frame.event && frame.event.display;
    if (!d || !Array.isArray(d.menuOptions)) return [];
    return d.menuOptions;
  }

  function renderFrame(frame) {
    clearWaitTimer();
    state.frame = frame;

    const sc = frame.scenario || {};
    const res = frame.resolved || {};
    const world = frame.world || {};
    const wopt = world.worldOption || {};
    const place = world.place || {};
    const ev = frame.event || {};
    const disp = ev.display || {};

    // Header badges & selectors
    elScenarioBadge.textContent = sc.name || "Unknown";
    const uiList = (sc.capabilities && sc.capabilities.supportedUIModes) || ["cui"];
    elCapBadge.textContent = `UI: ${uiList.join("/")}`;

    if (wopt.language) elSelLang.value = wopt.language;
    if (res.activeInput) elSelInput.value = res.activeInput;

    // Capability Negotiation: CUI-only scenarios lock to CUI unless user toggles 2D preview
    const cuiOnly = Boolean(res.cuiOnly);
    elPreview2dWrap.classList.toggle("hidden", !cuiOnly);
    const useCui = (res.activeUI === "cui") && !(cuiOnly && state.preview2d);
    const use3d = !useCui && res.activeUI === "gui3d" && window.HizardryMaze3D && window.HizardryMaze3D.isSupported();
    elSelUi.value = useCui ? "cui" : (use3d ? "gui3d" : "gui2d");

    elGuiWorkspace.classList.toggle("hidden", useCui);
    elCuiWorkspace.classList.toggle("hidden", !useCui);
    elTitleOverlay.classList.add("hidden");

    // Policy A: manual AutoSave button enabled only in Castle / Edge of Town
    const curPlaceName = place.name || "";
    elBtnSave.disabled = !(curPlaceName === "InCastle" || curPlaceName === "InEdgeOfTown");

    // Play BGM / SE via AudioManager
    if (window.HizardryAudio) {
      window.HizardryAudio.applyFrameAudio(frame.audio, wopt);
    }

    // Reset cursor to default option or 0
    const opts = getEnabledMenuOptions(frame);
    const defIdx = opts.findIndex((o) => o.isDefault && o.enabled !== false);
    const firstEnabled = opts.findIndex((o) => o.enabled !== false);
    state.cursorIndex = defIdx >= 0 ? defIdx : (firstEnabled >= 0 ? firstEnabled : 0);

    // Render Party Roster Bar (shared by CUI, 2D GUI, and 3D GUI views)
    renderPartyBar(world.party || []);

    if (useCui) {
      if (window.HizardryMaze3D) window.HizardryMaze3D.stop();
      resetVisualEffects();
      renderCuiView(frame, cuiOnly, opts, disp);
    } else {
      renderGui2dView(frame, place, world, wopt, ev, disp, opts, use3d);
    }

    // Handle 1-slot type-ahead / deferred skip / WaitClock auto-advance cleanly
    const itype = ev.inputType || {};
    const freeMazeNow = isFreeMazeFrame(frame);

    // 0. If this frame entered phrase-input mode (e.g. direct spell/trap typing like "dios" without '/'),
    // replay any characters buffered while the triggering key was in flight so ZERO keystrokes are dropped!
    if (disp.needPhrase) {
      state.pendingAction = null;
      if (state.pendingPhraseKeys.length > 0) {
        const activeInp = useCui ? elCuiPhraseInput : elPhraseInput;
        const buffered = state.pendingPhraseKeys.slice();
        state.pendingPhraseKeys = [];
        let shouldSubmit = false;
        for (const k of buffered) {
          if (k === "ENTER") {
            shouldSubmit = true;
            break;
          } else if (k === "ESC") {
            activeInp.value = "";
            shouldSubmit = true;
            break;
          } else if (k === "BACKSPACE") {
            activeInp.value = activeInp.value.slice(0, -1);
          } else if (k === "SPACE") {
            activeInp.value += " ";
          } else if (typeof k === "string" && k.length === 1) {
            activeInp.value += k;
          }
        }
        activeInp.focus();
        const len = activeInp.value.length;
        try { activeInp.setSelectionRange(len, len); } catch {}
        if (shouldSubmit) {
          submitPhraseInput(activeInp);
          return;
        }
      }
    } else {
      state.pendingPhraseKeys = [];
    }

    // 1. Flush buffered user action (maze move/turn during Ouch/step flash, or fast menu combo)
    if (state.pendingAction) {
      const act = state.pendingAction;
      state.pendingAction = null;
      const nonSkippableWait = (itype.kind === "wait_clock" && !itype.skippable);
      const canFire = !disp.needPhrase && !nonSkippableWait && (!act.onlyInFreeMaze || freeMazeNow);
      if (canFire) {
        sendGameInput(act.key, act.raw);
        return;
      }
    }

    // 2. Schedule WaitClock auto-advance (or flush deferred typewriter skip ONLY if still in wait_clock)
    if (itype.kind === "wait_clock") {
      if (state.pendingSkip && itype.skippable) {
        const sk = state.pendingSkip;
        state.pendingSkip = null;
        sendGameInput(sk.key || "SPACE", sk.raw ?? false);
        return;
      }
      state.pendingSkip = null;
      const ms = Math.abs(itype.ms || 0);
      state.waitTimer = setTimeout(() => {
        sendGameInput("CLOCK", false);
      }, Math.max(20, ms));
    } else {
      // Typewriter already finished -> discard any pendingSkip so the completed message stays readable!
      state.pendingSkip = null;
    }
  }

  function isHalfCode(cp) {
    return cp <= 0x7f || cp === 0x00a5 || cp === 0x203e || (cp >= 0xff61 && cp <= 0xff9f);
  }

  function renderCuiGridHtml(screenText, sgrText) {
    const rows = String(screenText || "").split("\n");
    const sgrRows = String(sgrText || "").split("\n");
    return rows.map((row, rIdx) => {
      if (!row) return '<span class="row"> </span>';
      const chars = Array.from(row);
      const sgrChars = Array.from(sgrRows[rIdx] || "");
      let out = '<span class="row">';
      let plainAsciiBuf = "";
      const flushAscii = () => {
        if (plainAsciiBuf) {
          out += escapeHtml(plainAsciiBuf);
          plainAsciiBuf = "";
        }
      };
      for (let i = 0; i < chars.length; i++) {
        const ch = chars[i];
        const code = sgrChars[i] || ".";
        const hasColor = code !== "." && code !== " ";
        const cp = ch.codePointAt(0);
        if (!hasColor && cp <= 0x7f) {
          plainAsciiBuf += ch;
        } else {
          flushAscii();
          const wCls = isHalfCode(cp) ? "c1" : "c2";
          const cCls = hasColor ? ` sgr-${code}` : "";
          out += `<span class="${wCls}${cCls}">${escapeHtml(ch)}</span>`;
        }
      }
      flushAscii();
      out += "</span>";
      return out;
    }).join("");
  }

  function renderCuiView(frame, cuiOnly, opts, disp) {
    elCuiTerminal.innerHTML = renderCuiGridHtml(frame.cuiScreen || "", frame.cuiScreenSgr || "");
    if (cuiOnly) {
      elCuiNotice.textContent = "このシナリオは CUI 専用として宣言されているため、CUI モードで起動しました（右上の「2Dプレビュー」で2D表示も確認できます）。";
      elCuiNotice.classList.remove("hidden");
    } else {
      elCuiNotice.classList.add("hidden");
    }

    // Render clickable menu strip under CUI terminal too!
    elCuiMenuStrip.innerHTML = "";
    opts.forEach((opt, idx) => {
      const btn = makeMenuButton(opt, idx);
      elCuiMenuStrip.appendChild(btn);
    });

    const isPhrase = Boolean(disp.needPhrase);
    elCuiPhraseForm.classList.toggle("hidden", !isPhrase);
    if (isPhrase) {
      elCuiPhraseInput.value = disp.phrasePrefill || "";
      elCuiPhraseInput.focus();
      const len = elCuiPhraseInput.value.length;
      try { elCuiPhraseInput.setSelectionRange(len, len); } catch {}
    }
  }

  function renderGui2dView(frame, place, world, wopt, ev, disp, opts, use3d = false) {
    const pName = place.name || "";
    elPlaceLabel.textContent = frame.placeLabel || PLACE_LABELS[pName] || pName;
    if (frame.mazeView && frame.mazeView.floorName) {
      elFloorLabel.textContent = frame.mazeView.floorName;
    } else {
      elFloorLabel.textContent = frame.saveNotice || "";
    }

    const inDungeonPlace = ["InMaze", "InBattle", "FindTreasureChest", "Camping"].includes(pName);
    const effects = (frame.visual && frame.visual.effects) || null;

    // 1. Viewport Background vs 3D WebGL / Classic 2D Perspective Maze
    if (inDungeonPlace && frame.mazeView) {
      elBgImage.classList.add("hidden");
      if (use3d && window.HizardryMaze3D && window.HizardryMaze3D.updateFrame(elMaze3dCanvas, frame.mazeView, effects)) {
        elMazeCanvas.classList.add("hidden");
        elMaze3dCanvas.classList.remove("hidden");
        const mv = frame.mazeView;
        const leftBadge = mv.superLight ? `<span style="color:#8ce0ff">✦ TRUE LIGHT</span>` : (mv.onLight ? `<span style="color:#ffe29e">☀ LIGHT</span>` : `<span></span>`);
        const rightBadge = mv.isInfinite ? `<span style="color:#c4b5fd">∞ ENDLESS FLOOR · 3D</span>` : `<span style="color:#9aa8c7">3D WebGL</span>`;
        const centerMsg = mv.inStone ? `<div class="hud3d-center-msg" style="color:#e05252">IN SOLID ROCK !!</div>`
                        : mv.inDark  ? `<div class="hud3d-center-msg">— 暗闇 (DARK ZONE) —</div>`
                        : "";
        elHud3dBadges.innerHTML = `${leftBadge}${rightBadge}${centerMsg}`;
        elHud3dBadges.classList.remove("hidden");
      } else {
        if (window.HizardryMaze3D) window.HizardryMaze3D.stop();
        elMaze3dCanvas.classList.add("hidden");
        elHud3dBadges.classList.add("hidden");
        elMazeCanvas.classList.remove("hidden");
        window.HizardryMaze2D.renderMaze2D(elMazeCanvas, frame.mazeView);
      }
    } else if (frame.visual && frame.visual.backgroundPath) {
      if (window.HizardryMaze3D) window.HizardryMaze3D.stop();
      elMazeCanvas.classList.add("hidden");
      elMaze3dCanvas.classList.add("hidden");
      elHud3dBadges.classList.add("hidden");
      const src = "/" + frame.visual.backgroundPath.replace(/^\/+/, "");
      if (elBgImage.getAttribute("src") !== src) elBgImage.src = src;
      elBgImage.classList.remove("hidden");
    } else {
      if (window.HizardryMaze3D) window.HizardryMaze3D.stop();
      elMazeCanvas.classList.add("hidden");
      elMaze3dCanvas.classList.add("hidden");
      elHud3dBadges.classList.add("hidden");
      elBgImage.classList.add("hidden");
    }

    // 2. Battle Enemy Foreground Sprite (lead 1st group) + CUI-style All-Groups Roster Box
    // Hide battle layer & enemy roster while Status Sheet or Automap overlay is open (e.g. pressing '?' in battle)
    const enemyVis = (frame.visual && frame.visual.enemyVisuals) || [];
    if (pName === "InBattle" && enemyVis.length > 0 && ev.type !== "ShowStatus" && ev.type !== "ShowMap") {
      const lead = enemyVis.find((g) => g.aliveCount > 0) || enemyVis[0];
      elBattleLayer.innerHTML = "";
      const stage = document.createElement("div");
      stage.className = "enemy-stage";
      if (lead.imagePath) {
        const img = document.createElement("img");
        const isJpg = /\.(jpe?g)(\?|$)/i.test(lead.imagePath);
        img.className = "enemy-sprite-img" + (isJpg ? " sprite-opaque-fade" : "");
        img.src = "/" + lead.imagePath.replace(/^\/+/, "");
        img.alt = lead.displayName || "Enemy";
        stage.appendChild(img);
      } else if (lead.ascii) {
        const pre = document.createElement("pre");
        pre.className = "enemy-sprite-ascii";
        pre.textContent = lead.ascii;
        stage.appendChild(pre);
      }
      elBattleLayer.appendChild(stage);
      elBattleLayer.classList.remove("hidden");

      // Render ALL enemy groups (up to 4 rows, CUI-proportioned box) with healthy/active count in parentheses
      const rows = enemyVis.slice(0, 4).map((g, idx) => {
        const lineNo = g.line ?? (idx + 1);
        const total = g.count ?? 0;
        const active = (g.activeCount !== undefined && g.activeCount !== null) ? g.activeCount : (g.aliveCount ?? total);
        const dimCls = active === 0 ? " enemy-roster-dim" : "";
        return `<div class="enemy-roster-row${dimCls}">
          <span class="er-line">${lineNo})</span>
          <span class="er-total">${total}</span>
          <span class="er-name">${escapeHtml(g.displayName || "")}</span>
          <span class="er-active">(${active})</span>
        </div>`;
      }).join("");
      elEnemyRosterBox.innerHTML = rows;
      elEnemyRosterBox.classList.remove("hidden");
    } else {
      elBattleLayer.classList.add("hidden");
      elEnemyRosterBox.classList.add("hidden");
    }

    // 3. Picture Overlay (Events / NPCs: composited center-stage directly over dungeon/town background!)
    if (frame.pictureImagePath && pName !== "InBattle") {
      const pSrc = frame.pictureImagePath.startsWith("/") ? frame.pictureImagePath : ("/" + frame.pictureImagePath.replace(/^\/+/, ""));
      if (elPicImg.getAttribute("src") !== pSrc) elPicImg.src = pSrc;
      elPicImg.classList.toggle("sprite-opaque-fade", /\.(jpe?g)(\?|$)/i.test(pSrc));
      elPicImg.classList.remove("hidden");
      elPicAscii.classList.add("hidden");
    } else if (frame.pictureAscii && pName !== "InBattle") {
      elPicImg.classList.add("hidden");
      elPicAscii.textContent = frame.pictureAscii;
      elPicAscii.classList.remove("hidden");
    } else {
      elPicImg.classList.add("hidden");
      elPicAscii.classList.add("hidden");
    }

    // 4. Flash Banner (e.g. Ouch!! / ↑)
    if (disp.flashBox) {
      elFlashBanner.textContent = disp.flashBox.trim();
      elFlashBanner.classList.remove("hidden");
    } else {
      elFlashBanner.classList.add("hidden");
    }

    // 4b. Visual Effects synced 1:1 with CUI engine (frame shake, enemy hit shake, stairs up/down scroll)
    applyVisualEffects(effects, pName, use3d && inDungeonPlace && Boolean(frame.mazeView));

    // 5. Status Sheet Overlay (ShowStatus)
    if (ev.type === "ShowStatus" && frame.statusScreen && frame.statusScreen.character) {
      renderStatusOverlay(frame.statusScreen, disp.commandBox || null);
      elStatusOverlay.classList.remove("hidden");
    } else {
      elStatusOverlay.classList.add("hidden");
    }

    // 6. Full Automap Overlay (ShowMap / Dumapic)
    if (ev.type === "ShowMap" && frame.mazeView) {
      elMapOverlayTitle.textContent = ev.message || frame.mazeView.floorName || "AUTOMAP";
      window.HizardryMaze2D.renderMiniMap2D(elFullMapCanvas, frame.mazeView, "AlwaysN", true);
      elMapOverlay.classList.remove("hidden");
    } else {
      elMapOverlay.classList.add("hidden");
    }

    // 7. Free maze exploration flag (renders exploration commands in the right Command Window instead of shifting viewport)
    const showNav = pName === "InMaze" && !disp.messageBox && !disp.needPhrase && opts.length === 0 && ev.type !== "ShowMap";

    // 8. Live Mini-Map & Compass (shown ONLY inside dungeon places; hidden in Town / Title)
    if (elMinimapBox) elMinimapBox.classList.toggle("hidden", !inDungeonPlace);
    if (inDungeonPlace) {
      elCompassBadge.textContent = (frame.mazeView && frame.mazeView.position && frame.mazeView.position.direction) || "—";
      window.HizardryMaze2D.renderMiniMap2D(elMinimapCanvas, frame.mazeView, wopt.minimapType || "Normal", false);
    }

    // 9. Message Box (flashBox is rendered on the main viewport's #flashBanner, so never duplicate it here)
    const msgParts = [];
    const isEng = (wopt.language === "ENG");
    if (disp.messageBox) {
      msgParts.push(disp.messageBox);
    } else if (pName === "FindTreasureChest") {
      msgParts.push(isEng ? "You found a treasure chest." : "宝箱を見つけた。");
    }
    if (ev.type === "ShowMap" && ev.message) msgParts.push(ev.message);
    if (frame.saveNotice) msgParts.push(`[${frame.saveNotice}]`);
    const idleMazeMsg = isEng
      ? "Explore the maze with Arrow keys, WASD, or the Command buttons."
      : "方向キー / WASD / コマンドボタンで迷宮を探索してください。";
    elMessageContent.textContent = msgParts.join("\n\n") || (showNav ? idleMazeMsg : "");

    // 10. Structured Command Menu & Text Phrase Input
    const isShowMap = (ev.type === "ShowMap");
    elCommandRaw.classList.toggle("hidden", !disp.commandBox || opts.length > 0 || showNav || isShowMap);
    if (disp.commandBox) elCommandRaw.textContent = disp.commandBox;

    elMenuList.classList.toggle("menu-list-grid", showNav || isShowMap);
    elMenuList.innerHTML = "";
    if (showNav) {
      MAZE_NAV_COMMANDS.forEach((cmd) => {
        const btn = document.createElement("button");
        btn.type = "button";
        btn.className = "menu-item maze-cmd-item" + (cmd.accent ? " " + cmd.accent : "");
        const label = isEng ? cmd.labelEng : cmd.labelJpn;
        btn.innerHTML = `
          <span class="menu-key">${escapeHtml(cmd.key.toUpperCase())}</span>
          <span class="menu-label">${escapeHtml(label)}</span>
        `;
        btn.addEventListener("click", () => sendGameInput(cmd.key, false));
        elMenuList.appendChild(btn);
      });
    } else if (isShowMap) {
      const mapCmds = [
        { key: "w", labelEng: "North", labelJpn: "北へ (↑)" },
        { key: "s", labelEng: "South", labelJpn: "南へ (↓)" },
        { key: "a", labelEng: "West",  labelJpn: "西へ (←)" },
        { key: "d", labelEng: "East",  labelJpn: "東へ (→)" }
      ];
      if (ev.showMark) {
        mapCmds.push(
          { key: "p", labelEng: "Prev Floor", labelJpn: "上の階" },
          { key: "n", labelEng: "Next Floor", labelJpn: "下の階" },
          { key: "m", labelEng: "Move Here",  labelJpn: "ここへ移動", accent: "maze-cmd-camp" }
        );
      }
      mapCmds.push({ key: "l", labelEng: "Leave (ESC)", labelJpn: "閉じる (ESC)" });
      mapCmds.forEach((cmd) => {
        const btn = document.createElement("button");
        btn.type = "button";
        btn.className = "menu-item maze-cmd-item" + (cmd.accent ? " " + cmd.accent : "");
        const label = isEng ? cmd.labelEng : cmd.labelJpn;
        btn.innerHTML = `
          <span class="menu-key">${escapeHtml(cmd.key.toUpperCase())}</span>
          <span class="menu-label">${escapeHtml(label)}</span>
        `;
        btn.addEventListener("click", () => sendGameInput(cmd.key, false));
        elMenuList.appendChild(btn);
      });
    } else {
      opts.forEach((opt, idx) => {
        elMenuList.appendChild(makeMenuButton(opt, idx));
      });
    }

    const isPhrase = Boolean(disp.needPhrase);
    elPhraseForm.classList.toggle("hidden", !isPhrase);
    if (isPhrase) {
      elPhraseInput.value = disp.phrasePrefill || "";
      elPhraseInput.focus();
      const len = elPhraseInput.value.length;
      try { elPhraseInput.setSelectionRange(len, len); } catch {}
    }

    // Show Confirm button when waiting for a single key without explicit menu options
    const itype = ev.inputType || {};
    const needConfirm = !isPhrase && opts.length === 0 && !showNav && !isShowMap && itype.kind === "single_key";
    elConfirmBar.classList.toggle("hidden", !needConfirm);

    // Maze event/message, Camping & Treasure Chest attention cue:
    // - Dim ONLY the dungeon background layer (veil z-index: 5, leaving NPC/Chest/Enemy sprites at z-index: 8 full brightness!)
    // - Highlight & flash the right-hand Message Box border cleanly during maze events (no flickering header text badge)
    const mazeEventActive = (pName === "InMaze") && ev.type !== "ShowMap" && Boolean(disp.messageBox || isPhrase || opts.length > 0);
    const campActive = (pName === "Camping");
    const chestActive = (pName === "FindTreasureChest");
    if (elMazeFocusVeil) {
      elMazeFocusVeil.classList.toggle("active", mazeEventActive || campActive || chestActive);
    }
    if (elMessageBox) {
      if (mazeEventActive) {
        const curMsg = (disp.messageBox || "").trim();
        const isNewMsg = Boolean(curMsg) && (state.lastMazeMessage === "" || !curMsg.startsWith(state.lastMazeMessage));
        elMessageBox.classList.add("msg-attention");
        if (isNewMsg) {
          elMessageBox.classList.remove("msg-flash");
          void elMessageBox.offsetWidth;
          elMessageBox.classList.add("msg-flash");
        }
        state.lastMazeMessage = curMsg;
      } else {
        elMessageBox.classList.remove("msg-attention", "msg-flash");
        state.lastMazeMessage = "";
      }
    }

    if (showNav) {
      elInputHint.textContent = isEng ? "Arrows / WASD / Click" : "矢印 / WASD / クリック";
    } else {
      elInputHint.textContent = (frame.resolved && frame.resolved.activeInput === "direct_key")
        ? "キー直押し / クリック"
        : "↑↓+Enter / クリック / キー";
    }
  }

  function resetVisualEffects() {
    if (elViewportPanel) elViewportPanel.style.transform = "";
    if (elMazeFocusVeil) elMazeFocusVeil.classList.remove("active");
    if (elMessageBox) elMessageBox.classList.remove("msg-attention", "msg-flash");
    state.lastMazeMessage = "";
    if (elStageFrame) {
      elStageFrame.style.transform = "";
      elStageFrame.classList.remove("hit-flash");
    }
    if (elBattleLayer) {
      elBattleLayer.style.transform = "";
      elBattleLayer.classList.remove("enemy-hit");
    }
    for (const cvs of [elMazeCanvas, elMaze3dCanvas]) {
      if (cvs) {
        cvs.style.transition = "";
        cvs.style.transform = "";
      }
    }
    state.lastSceneY = 0;
  }

  function applyVisualEffects(effects, placeName, active3d) {
    const fOff = (effects && Array.isArray(effects.frame)) ? effects.frame : [0, 0];
    const eOff = (effects && Array.isArray(effects.enemy)) ? effects.enemy : [0, 0];
    const sOff = (effects && Array.isArray(effects.scene)) ? effects.scene : [0, 0];

    const fx = Number(fOff[0]) || 0;
    const fy = Number(fOff[1]) || 0;
    const ex = Number(eOff[0]) || 0;
    const ey = Number(eOff[1]) || 0;
    const sy = Number(sOff[1]) || 0;

    // 1. Frame shake (wall hit / party damage in battle) on the dungeon stage frame
    if (elStageFrame) {
      elStageFrame.style.transform = (fx || fy)
        ? `translate(${fx * 7}px, ${fy * 7}px)`
        : "";
      elStageFrame.classList.toggle("hit-flash", placeName === "InBattle" && (fx !== 0 || fy !== 0));
    }

    // 2. Enemy hit shake + brief flash (when party attack/spell lands)
    if (elBattleLayer) {
      const hitEnemy = (ex !== 0 || ey !== 0);
      elBattleLayer.style.transform = hitEnemy
        ? `translate(${ex * 10}px, ${ey * 10}px)`
        : "";
      elBattleLayer.classList.toggle("enemy-hit", hitEnemy);
    }

    // 3. Stairs Up / Down vertical transition (sceneTrans without frame shake)
    const activeCanvas = active3d ? elMaze3dCanvas : elMazeCanvas;
    const otherCanvas = active3d ? elMazeCanvas : elMaze3dCanvas;
    if (otherCanvas) {
      otherCanvas.style.transition = "";
      otherCanvas.style.transform = "";
    }

    const stairsY = (fx === 0 && fy === 0) ? sy : 0;
    if (activeCanvas) {
      if (stairsY !== 0 || state.lastSceneY !== 0) {
        const pctY = (stairsY / 20) * 100;
        const jumpedFloor = Math.abs(stairsY - state.lastSceneY) > 15;
        if (jumpedFloor) {
          activeCanvas.style.transition = "none";
          activeCanvas.style.transform = `translateY(${pctY}%)`;
          void activeCanvas.offsetHeight;
        } else {
          activeCanvas.style.transition = "transform 55ms linear";
          activeCanvas.style.transform = stairsY === 0 ? "" : `translateY(${pctY}%)`;
        }
      } else {
        activeCanvas.style.transition = "";
        activeCanvas.style.transform = "";
      }
    }
    state.lastSceneY = stairsY;
  }

  function makeMenuButton(opt, idx) {
    const btn = document.createElement("button");
    btn.type = "button";
    btn.className = "menu-item" + (idx === state.cursorIndex ? " menu-selected" : "");
    btn.disabled = opt.enabled === false;
    btn.dataset.index = String(idx);
    btn.innerHTML = `
      <span class="menu-key">${escapeHtml(opt.key.toUpperCase())}</span>
      <span class="menu-label">${escapeHtml(opt.label)}</span>
    `;
    btn.addEventListener("mouseenter", () => {
      if (opt.enabled !== false) {
        state.cursorIndex = idx;
        refreshCursorHighlight();
      }
    });
    btn.addEventListener("click", () => {
      if (opt.enabled !== false) sendGameInput(opt.key, false);
    });
    return btn;
  }

  function refreshCursorHighlight() {
    for (const container of [elMenuList, elCuiMenuStrip]) {
      const items = container.querySelectorAll(".menu-item");
      items.forEach((el) => {
        const idx = parseInt(el.dataset.index, 10);
        el.classList.toggle("menu-selected", idx === state.cursorIndex);
      });
    }
  }

  function renderStatusOverlay(ss, altCommandBox = null) {
    const c = ss.character;
    const hl = new Set(ss.highlightItems || []);
    const bp = c.baseParam || {};
    const ep = c.effectiveParam || bp;
    const mMp = (c.mp && c.mp.mage) || [0, 0, 0, 0, 0, 0, 0];
    const mMax = (c.maxmp && c.maxmp.mage) || [0, 0, 0, 0, 0, 0, 0];
    const pMp = (c.mp && c.mp.priest) || [0, 0, 0, 0, 0, 0, 0];
    const pMax = (c.maxmp && c.maxmp.priest) || [0, 0, 0, 0, 0, 0, 0];
    const stArr = c.statusErrors || [];
    const statusText = c.statusText || (stArr.length > 0 ? stArr.join(", ") : "OK");
    const statusCls = (c.statusText || stArr.length > 0) ? "status-bad" : "status-ok";

    const attrDefs = [
      ["STR", "str"],
      ["I.Q.", "iq"],
      ["PIE", "pie"],
      ["VIT", "vit"],
      ["AGI", "agi"],
      ["LUK", "luk"]
    ];
    const attrsHtml = attrDefs.map(([label, key]) => {
      const eff = ep[key] ?? "-";
      const base = bp[key];
      const delta = (typeof eff === "number" && typeof base === "number" && eff !== base)
        ? `<span class="attr-delta">${eff > base ? `+${eff - base}` : eff - base}</span>`
        : "";
      return `<div class="sheet-row"><span class="sheet-label">${label}</span><span class="sheet-val">${eff}${delta}</span></div>`;
    }).join("");

    const hpRatio = c.maxhp > 0 ? Math.max(0, Math.min(100, (c.hp / c.maxhp) * 100)) : 0;
    const hpCol = hpRatio > 50 ? "var(--hp-good)" : hpRatio > 22 ? "var(--hp-warn)" : "var(--hp-crit)";
    const expNext = c.canLevelUp
      ? `<span class="lvup-badge">LV UP!</span>`
      : `<span class="sheet-sub">次 ${Number(c.nextLvExp || 0).toLocaleString()}</span>`;

    const renderMpCells = (curArr, maxArr, cls) =>
      [0, 1, 2, 3, 4, 5, 6].map((i) => {
        const cur = curArr[i] ?? 0;
        const mx = maxArr[i] ?? 0;
        const activeCls = mx > 0 ? (cur > 0 ? cls : "mp-empty") : "mp-zero";
        return `<td class="${activeCls}">${cur}/${mx}</td>`;
      }).join("");

    const itemsHtml = (c.items || []).map((it) => {
      const cls = ["item-row", it.equipped ? "equipped" : "", hl.has(it.slot) ? "highlighted" : ""].join(" ");
      const nm = it.identified ? it.name : it.nameUndetermined;
      const slotKey = String(it.slot || "").toLowerCase();
      return `<button type="button" class="${cls}" data-slot="${escapeHtml(slotKey)}" title="クリックして選択 (${escapeHtml(it.slot)})">
        <span class="item-slot">${escapeHtml(it.slot)}</span>
        <span class="item-name">${it.equipped ? "★ " : ""}${escapeHtml(nm)}</span>
      </button>`;
    }).join("") || `<div class="item-empty">(所持品なし)</div>`;

    const titlesHtml = (c.titles && c.titles.length)
      ? `<div style="margin-top:4px;display:flex;flex-wrap:wrap;gap:4px;">${c.titles.map(t => `<span style="display:inline-block;padding:1px 7px;border-radius:999px;font-size:11px;background:rgba(218,165,32,0.18);border:1px solid #d4a72c;color:#f2cc60;">★ ${escapeHtml(t)}</span>`).join("")}</div>`
      : "";

    elStatusOverlay.innerHTML = `
      <div class="sheet-header">
        <div>
          <span class="sheet-name">${escapeHtml(c.name)}</span>
          <span class="sheet-meta">${escapeHtml(c.alignment)} · ${escapeHtml(c.race)} · ${escapeHtml(c.job)}</span>
          ${titlesHtml}
        </div>
        <div class="sheet-header-right">
          <span class="badge badge-scenario">LV ${c.lv}</span>
          <span class="sheet-status ${statusCls}">${escapeHtml(statusText)}</span>
        </div>
      </div>

      <div class="sheet-columns">
        <div class="sheet-section">
          <div class="sheet-sec-title">能力値</div>
          <div class="sheet-rows">${attrsHtml}</div>
        </div>
        <div class="sheet-section">
          <div class="sheet-sec-title">ステータス</div>
          <div class="sheet-rows">
            <div class="sheet-row">
              <span class="sheet-label">HP</span>
              <span class="sheet-val">${c.hp} / ${c.maxhp}</span>
            </div>
            <div class="hp-bar-track"><div class="hp-bar-fill" style="width:${hpRatio}%;background:${hpCol};"></div></div>
            <div class="sheet-row"><span class="sheet-label">AC</span><span class="sheet-val">${c.ac}</span></div>
            <div class="sheet-row"><span class="sheet-label">GOLD</span><span class="sheet-val">${Number(c.gold || 0).toLocaleString()} GP</span></div>
            <div class="sheet-row"><span class="sheet-label">EXP</span><span class="sheet-val">${Number(c.exp || 0).toLocaleString()} ${expNext}</span></div>
            <div class="sheet-row"><span class="sheet-label">AGE / RIP</span><span class="sheet-val">${c.age}歳 · 討伐 ${c.marks ?? 0} · 死亡 ${c.rips ?? 0}</span></div>
          </div>
        </div>
      </div>

      <div class="sheet-section">
        <div class="sheet-sec-title">呪文回数 (MP)</div>
        <table class="mp-table">
          <thead>
            <tr><th>系統</th><th>LV1</th><th>LV2</th><th>LV3</th><th>LV4</th><th>LV5</th><th>LV6</th><th>LV7</th></tr>
          </thead>
          <tbody>
            <tr><th>MAGE</th>${renderMpCells(mMp, mMax, "mp-mage")}</tr>
            <tr><th>PRIEST</th>${renderMpCells(pMp, pMax, "mp-priest")}</tr>
          </tbody>
        </table>
      </div>

      <div class="sheet-section">
        ${altCommandBox
          ? `<div class="sheet-sec-title">呪文書 (SPELLBOOK)</div><pre class="spellbook-pre">${escapeHtml(altCommandBox.trim())}</pre>`
          : `<div class="sheet-sec-title">所持品 (${(c.items || []).length} / 10)</div><div class="item-list">${itemsHtml}</div>`
        }
      </div>
    `;

    elStatusOverlay.querySelectorAll(".item-row[data-slot]").forEach((btn) => {
      btn.addEventListener("click", () => {
        if (btn.dataset.slot) sendGameInput(btn.dataset.slot, false);
      });
    });
  }

  function renderPartyBar(party) {
    elPartyGrid.innerHTML = "";
    for (let i = 0; i < 6; i++) {
      const c = party[i];
      const row = document.createElement("div");
      if (!c) {
        row.className = "party-row empty";
        row.innerHTML = `
          <span class="col-num">${i + 1}</span>
          <span class="col-name">—</span>
          <span class="col-class"></span>
          <span class="col-lv"></span>
          <span class="col-ac"></span>
          <span class="col-hp"></span>
          <span class="col-status"></span>
        `;
      } else {
        row.className = "party-row";
        const ratio = c.maxhp > 0 ? Math.max(0, Math.min(100, (c.hp / c.maxhp) * 100)) : 0;
        const hpCol = ratio > 50 ? "var(--hp-good)" : ratio > 22 ? "var(--hp-warn)" : "var(--hp-crit)";
        const stArr = c.statusErrors || [];
        const cmdText = c.battleCommand || null;
        const errText = c.statusText || (stArr.length > 0 ? stArr[0] : "");
        let statusText = "OK";
        let statusCls = "status-ok";
        if (cmdText) {
          statusText = cmdText;
          statusCls = "status-cmd";
        } else if (errText) {
          statusText = errText;
          statusCls = "status-bad";
        }
        const lvUpHtml = c.canLevelUp
          ? `<span class="party-lvup-mark active" title="宿屋でレベルアップ可能 (Ready to level up)">@</span>`
          : `<span class="party-lvup-mark" aria-hidden="true"></span>`;
        row.innerHTML = `
          <span class="col-num">${i + 1}</span>
          <span class="col-name">${escapeHtml(c.name)}</span>
          <span class="col-class">${escapeHtml(c.alignment)}-${escapeHtml(c.job)}</span>
          <span class="col-lv">${c.lv}</span>
          <span class="col-ac">${c.ac}</span>
          <span class="col-hp">
            <span class="hp-nums">${c.hp}/${c.maxhp}</span>
            <span class="hp-bar-track hp-bar-inline"><span class="hp-bar-fill" style="width:${ratio}%;background:${hpCol};"></span></span>
          </span>
          <span class="col-status ${statusCls}"><span class="status-label">${escapeHtml(statusText)}</span>${lvUpHtml}</span>
        `;
        // Clicking a party row sends numeric key "1".."6" when selecting a character!
        row.addEventListener("click", () => {
          sendGameInput(String(i + 1), false);
        });
      }
      elPartyGrid.appendChild(row);
    }
  }

  function escapeHtml(s) {
    return String(s ?? "")
      .replace(/&/g, "&amp;")
      .replace(/</g, "&lt;")
      .replace(/>/g, "&gt;")
      .replace(/"/g, "&quot;");
  }

  // ========================================================================
  // Keyboard Input (Cursor Selection + Direct Key Shortcuts + Arrow Maze Move)
  // ========================================================================

  function moveCursor(delta) {
    const opts = getEnabledMenuOptions(state.frame);
    if (opts.length === 0) return false;
    let idx = state.cursorIndex;
    for (let step = 0; step < opts.length; step++) {
      idx = (idx + delta + opts.length) % opts.length;
      if (opts[idx].enabled !== false) {
        state.cursorIndex = idx;
        refreshCursorHighlight();
        return true;
      }
    }
    return false;
  }

  window.addEventListener("keydown", (e) => {
    if (!elModal.classList.contains("hidden")) {
      if (e.key === "Escape") elModal.classList.add("hidden");
      return;
    }

    const active = document.activeElement;
    if (active && (active.tagName === "INPUT" || active.tagName === "TEXTAREA" || active.tagName === "SELECT")) {
      return;
    }

    // Classic Title Screen keyboard handling (R / L / N / S / Arrows / Enter / Y / N / Esc)
    if (state.inTitle) {
      const k = e.key.toLowerCase();
      if (state.titleConfirmMode) {
        e.preventDefault();
        if (k === "y" || e.key === "Enter") {
          const m = state.titleConfirmMode;
          cancelTitleConfirm();
          startScenario(state.currentScenarioPath, m);
        } else if (k === "n" || e.key === "Escape") {
          cancelTitleConfirm();
        }
        return;
      }
      const optsT = state.titleOptions || [];
      if (e.key === "ArrowUp" && optsT.length > 0) {
        e.preventDefault();
        state.titleCursor = (state.titleCursor - 1 + optsT.length) % optsT.length;
        refreshTitleCursor();
        return;
      }
      if (e.key === "ArrowDown" && optsT.length > 0) {
        e.preventDefault();
        state.titleCursor = (state.titleCursor + 1) % optsT.length;
        refreshTitleCursor();
        return;
      }
      if (e.key === "Enter" && optsT[state.titleCursor]) {
        e.preventDefault();
        chooseTitleOption(optsT[state.titleCursor].mode);
        return;
      }
      const direct = optsT.find((o) => o.key === k);
      if (direct) {
        e.preventDefault();
        chooseTitleOption(direct.mode);
      }
      return;
    }

    const frame = state.frame;
    if (!frame) return;
    const ev = frame.event || {};
    const disp = ev.display || {};
    const itype = ev.inputType || {};
    const opts = getEnabledMenuOptions(frame);
    const inFreeMaze = isFreeMazeFrame(frame);
    const inputMeta = { isRepeat: Boolean(e.repeat) };

    // Non-skippable WaitClock (e.g. stairs climb/descent animation): wait cleanly
    if (itype.kind === "wait_clock" && !itype.skippable) {
      return;
    }

    // Skippable WaitClock OUTSIDE free maze exploration (NPC typewriter, battle messages, Inn sleep):
    // Enter confirms highlighted option (e.g. Inn W)起きる), otherwise skip cleanly!
    if (itype.kind === "wait_clock" && itype.skippable && !inFreeMaze) {
      e.preventDefault();
      if (e.key === "Enter" && opts.length > 0 && opts[state.cursorIndex] && opts[state.cursorIndex].enabled !== false) {
        sendGameInput(opts[state.cursorIndex].key, false, inputMeta);
      } else if (e.key === "Escape") {
        sendGameInput("ESC", false, inputMeta);
      } else if (e.key === "Enter" || e.key === " ") {
        sendGameInput("SPACE", false, inputMeta);
      } else if (e.key.length === 1 && !e.ctrlKey && !e.metaKey && !e.altKey) {
        sendGameInput(e.key.toLowerCase(), false, inputMeta);
      } else {
        sendGameInput("SPACE", false, inputMeta);
      }
      return;
    }

    if (disp.needPhrase) {
      // Safety net: if phrase input is visible but lost focus right before a keystroke, re-focus & capture it!
      if (e.isComposing || e.key === "Process") return;
      const activeInp = elCuiWorkspace.classList.contains("hidden") ? elPhraseInput : elCuiPhraseInput;
      if (document.activeElement !== activeInp) {
        if (e.key === "Escape") {
          e.preventDefault();
          activeInp.value = "";
          submitPhraseInput(activeInp);
        } else if (e.key === "Enter") {
          e.preventDefault();
          submitPhraseInput(activeInp);
        } else if (e.key === "Backspace") {
          e.preventDefault();
          activeInp.focus();
          activeInp.value = activeInp.value.slice(0, -1);
        } else if (e.key.length === 1 && !e.ctrlKey && !e.metaKey && !e.altKey) {
          e.preventDefault();
          activeInp.focus();
          activeInp.value += e.key;
          const len = activeInp.value.length;
          try { activeInp.setSelectionRange(len, len); } catch {}
        }
      }
      return;
    }

    // While an alphabetic jump (e.g. 'd' -> "dios") is still in flight, capture Backspace & phrase Enter/Escape cleanly
    if (state.inFlight && !inFreeMaze) {
      if (e.key === "Backspace") {
        e.preventDefault();
        state.pendingPhraseKeys.push("BACKSPACE");
        return;
      }
      if (state.pendingPhraseKeys.length > 0) {
        if (e.key === "Enter") {
          e.preventDefault();
          state.pendingPhraseKeys.push("ENTER");
          return;
        }
        if (e.key === "Escape") {
          e.preventDefault();
          state.pendingPhraseKeys.push("ESC");
          return;
        }
      }
    }

    // Arrow keys: cursor selection when menu exists, Dumapic/Malor map scrolling, or maze movement
    const isShowMap = (ev.type === "ShowMap");
    if (e.key === "ArrowUp") {
      e.preventDefault();
      if (isShowMap) sendGameInput("w", false, inputMeta);
      else if (opts.length > 0) moveCursor(-1);
      else if (inFreeMaze) sendGameInput("w", false, inputMeta);
      return;
    }
    if (e.key === "ArrowDown") {
      e.preventDefault();
      if (isShowMap) sendGameInput("s", false, inputMeta);
      else if (opts.length > 0) moveCursor(1);
      return;
    }
    if (e.key === "ArrowLeft" && (inFreeMaze || isShowMap)) {
      e.preventDefault();
      sendGameInput("a", false, inputMeta);
      return;
    }
    if (e.key === "ArrowRight" && (inFreeMaze || isShowMap)) {
      e.preventDefault();
      sendGameInput("d", false, inputMeta);
      return;
    }

    if (e.key === "Enter") {
      e.preventDefault();
      if (opts.length > 0 && opts[state.cursorIndex] && opts[state.cursorIndex].enabled !== false) {
        sendGameInput(opts[state.cursorIndex].key, false, inputMeta);
      } else if (inFreeMaze) {
        sendGameInput("k", false, inputMeta);
      } else {
        sendGameInput("ENTER", false, inputMeta);
      }
      return;
    }

    if (e.key === "Escape") {
      e.preventDefault();
      sendGameInput("ESC", false, inputMeta);
      return;
    }

    if (e.key === " ") {
      e.preventDefault();
      sendGameInput("SPACE", false, inputMeta);
      return;
    }

    // Direct single-character key passthrough (Wizardry native keys: w/a/d/k/f/p/s/1-6/y/n...)
    if (e.key.length === 1 && !e.ctrlKey && !e.metaKey && !e.altKey) {
      e.preventDefault();
      sendGameInput(e.key.toLowerCase(), false, inputMeta);
    }
  });

  // ========================================================================
  // UI Button & Control Listeners
  // ========================================================================

  function submitPhraseInput(inputEl) {
    const rawVal = inputEl.value;
    inputEl.value = "";
    inputEl.blur();
    // Empty submit matches CUI-exe's Enter on blank line ("\n") so Ev.Ask exits conversation cleanly!
    const payload = rawVal.trim() === "" ? "\n" : rawVal;
    sendGameInput(payload, true);
  }

  elPhraseForm.addEventListener("submit", (e) => {
    e.preventDefault();
    submitPhraseInput(elPhraseInput);
  });

  elCuiPhraseForm.addEventListener("submit", (e) => {
    e.preventDefault();
    submitPhraseInput(elCuiPhraseInput);
  });

  [elPhraseInput, elCuiPhraseInput].forEach((inp) => {
    inp.addEventListener("keydown", (e) => {
      if (e.key === "Escape") {
        e.preventDefault();
        inp.value = "";
        submitPhraseInput(inp);
      }
    });
  });

  elBtnConfirm.addEventListener("click", () => sendGameInput("SPACE", false));

  elSelUi.addEventListener("change", () => {
    wsSend({ type: "preferences", prefs: { preferredUI: elSelUi.value } });
  });

  elSelInput.addEventListener("change", () => {
    wsSend({ type: "preferences", prefs: { preferredInput: elSelInput.value } });
  });

  elSelLang.addEventListener("change", () => {
    wsSend({ type: "preferences", prefs: { language: elSelLang.value } });
  });

  elChkPreview2d.addEventListener("change", () => {
    state.preview2d = elChkPreview2d.checked;
    if (state.frame) renderFrame(state.frame);
  });

  elBtnMute.addEventListener("click", () => {
    const nextMuted = !window.HizardryAudio.muted;
    window.HizardryAudio.setMuted(nextMuted);
    elBtnMute.textContent = nextMuted ? "🔇" : "🔊";
  });

  elVolBgm.addEventListener("input", () => {
    window.HizardryAudio.setBgmVolume(parseInt(elVolBgm.value, 10) / 100);
  });

  elBtnSave.addEventListener("click", () => {
    if (!elBtnSave.disabled) wsSend({ type: "save", slot: 0 });
  });

  elBtnTitle.addEventListener("click", () => {
    openTitleForScenario(state.currentScenarioPath);
  });

  elBtnTitleYes.addEventListener("click", () => {
    if (!state.titleConfirmMode) return;
    const m = state.titleConfirmMode;
    cancelTitleConfirm();
    startScenario(state.currentScenarioPath, m);
  });

  elBtnTitleNo.addEventListener("click", () => {
    cancelTitleConfirm();
  });

  async function openScenarioModal() {
    try {
      const resp = await fetch("/api/scenarios");
      const data = await resp.json();
      state.scenarios = data.scenarios || [];
    } catch {}
    elScenarioList.innerHTML = "";
    for (const sc of state.scenarios) {
      const btn = document.createElement("button");
      btn.type = "button";
      btn.className = "scenario-item";
      btn.innerHTML = `
        <div>
          <div class="scenario-item-title">${escapeHtml(sc.name)}</div>
          <div class="scenario-item-desc">${escapeHtml(sc.description)}</div>
        </div>
        <span class="badge">${escapeHtml((sc.uiModes || ["cui"]).join(" / "))}</span>
      `;
      btn.addEventListener("click", () => {
        elModal.classList.add("hidden");
        openTitleForScenario(sc.path, true);
      });
      elScenarioList.appendChild(btn);
    }
    elModal.classList.remove("hidden");
  }

  $("btnCloseModal").addEventListener("click", () => elModal.classList.add("hidden"));

  // Boot!
  connect();
})();
