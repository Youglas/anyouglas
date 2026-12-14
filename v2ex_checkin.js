/*
脚本名称：V2EX 每日签到

活动入口：V2EX https://www.v2ex.com/mission/daily 每日登录奖励

签到规则：每天领取一次铜币；领取后回查页面确认，未生效会重试

环境变量：v2ex_cookie（QX 环境，多账号以@隔开）

使用说明：添加重写规则后，在 Safari 登录 V2EX 并打开任意页面即可获取 Cookie（弹「Cookie 写入成功」）；之后定时任务自动签到

更新时间：2026-12-15


============ Quantumult X 配置 ============

[MITM]

hostname = %APPEND% www.v2ex.com


[rewrite_local]

^https:\/\/www\.v2ex\.com\/ url script-request-header https://cdn.jsdelivr.net/gh/Youglas/anyouglas@master/v2ex_checkin.js


[task_local]

10 9 * * * https://cdn.jsdelivr.net/gh/Youglas/anyouglas@master/v2ex_checkin.js, tag=V2EX 每日签到, enabled=true

*/


// ---------------------- 一般不动变量区域 ----------------------

const $ = new Env('V2EX 每日签到');

const origin = 'https://www.v2ex.com';

const v2ex_cookie_key = 'v2ex_cookie';

const Notify = 1;  // 0 为关闭通知, 1 为打开通知, 默认为 1

$.messages = [];  // 为通知准备的空数组


// ---------------------- 自定义变量区域 ----------------------

$.is_debug = ($.isNode() ? process.env.IS_DEBUG : $.getdata('is_debug')) || 'false';  // 调试模式

let cookie = ($.isNode() ? process.env.v2ex_cookie : $.getdata(v2ex_cookie_key)) || '', cookieArr = [];


// 主执行程序

!(async () => {

  // 检查变量
  await checkEnv();

  // 获取 Cookie
  if (isGetCookie = typeof $request !== 'undefined') {
    GetCookie();
    return;
  }

  // 未检测到账号变量, 退出
  if (!cookieArr[0]) {
    throw new Error(`❌ 未获取到 Cookie, 请先在 Safari 登录 V2EX 并打开任意页面`);
  } else {
    // 执行任务
    await main();
  }

})()

  .catch((e) => $.messages.push(e.message || e) && console.log(e))
  .finally(async () => {
    await sendMsg($.messages.join('\n'));
    $.done();
  })


// 脚本入口函数

async function main() {
  for (let i = 0; i < cookieArr.length; i++) {
    console.log(`账号[${i + 1}]开始执行`);

    $.message = '';
    $.result = '';
    $.cookie = cookieArr[i];
    $.idx = i;

    await checkin();

    console.log($.result);
    $.messages.push(`账号[${i + 1}] ${$.result.replace(/\n$/, '')}`);

    await $.wait(1000 * 3);
  }
}


// 获取 Cookie：只存带 A2 会话的，存好必弹通知确认
function GetCookie() {
  if ($request && $request.headers) {
    let headers = $request.headers;
    let ck = headers['Cookie'] || headers['cookie'] || '';
    if (!ck || !ck.includes('A2=')) {
      console.log(`⚠️ 本次请求没有 A2 会话 Cookie，跳过`);
      return;
    }
    let arr = cookie ? cookie.split('@') : [];
    // 按 A2 会话值判重：同一个账号每次请求 Cookie 字符串可能略有不同
    let a2 = (ck.match(/A2=([^;]+)/) || [])[1] || '';
    let idx = arr.findIndex((c) => ((c.match(/A2=([^;]+)/) || [])[1] || '') === a2);
    if (idx !== -1) {
      arr[idx] = ck;
      cookie = arr.join('@');
      $.setdata(cookie, v2ex_cookie_key);
      console.log(`🔄 账号[${idx + 1}] Cookie 已更新`);
      $.messages.push(`🔄 账号[${idx + 1}] Cookie 已更新`);
    } else {
      arr.push(ck);
      cookie = arr.join('@');
      $.setdata(cookie, v2ex_cookie_key);
      console.log(`Cookie: ${hideSensitiveData(ck, 6, 6)} \n`);
      $.messages.push(`🎉 Cookie 写入成功（共 ${arr.length} 个账号）`);
    }
  }
}


// 签到
async function checkin() {
  for (let attempt = 1; attempt <= 3; attempt++) {
    let html = await fetchPage('/mission/daily');
    if (!html) {
      $.result = `请求失败，请稍后再试\n`;
      return;
    }
    let title = (html.match(/<title>([^<]*)<\/title>/) || [])[1] || '';
    console.log(`页面标题: ${title.trim()}`);
    if (!html.includes('/signout')) {
      $.result = `Cookie 已失效，请重新在 Safari 登录 V2EX 抓取\n`;
      return;
    }
    let days = (html.match(/已连续登录\s*(\d+)\s*天/) || [])[1] || '?';
    if (html.includes('每日登录奖励已领取')) {
      $.result = `今日已签到，连续 ${days} 天\n`;
      return;
    }
    let once = (html.match(/\/mission\/daily\/redeem\?once=(\d+)/) || [])[1];
    if (!once) {
      // 已登录但没有领取链接：视为今日已领取
      $.result = `今日已签到，连续 ${days} 天\n`;
      return;
    }
    await fetchPage(`/mission/daily/redeem?once=${once}`);
    let verify = await fetchPage('/mission/daily');
    if (verify && verify.includes('每日登录奖励已领取')) {
      let d2 = (verify.match(/已连续登录\s*(\d+)\s*天/) || [])[1] || days;
      $.result = `签到成功，连续 ${d2} 天\n`;
      return;
    }
    console.log(`第 ${attempt} 次领取未生效，重试`);
    await $.wait(3000);
  }
  $.result = `签到失败：领取未生效，请重新抓取 Cookie\n`;
}


function fetchPage(path) {
  return new Promise((resolve) => {
    let options = {
      url: origin + path,
      headers: {
        'Cookie': $.cookie,
        'User-Agent': 'Mozilla/5.0 (iPhone; CPU iPhone OS 17_0 like Mac OS X) AppleWebKit/605.1.15 (KHTML, like Gecko) Version/17.0 Mobile/15E148 Safari/604.1',
        'Accept-Language': 'zh-CN,zh;q=0.9,en;q=0.8',
        'Referer': origin + '/'
      }
    };
    $.get(options, (err, resp, data) => {
      if (err) {
        console.log(`请求 ${path} 失败: ${err}`);
        resolve('');
      } else {
        resolve(data || '');
      }
    });
  });
}


// 检查变量
async function checkEnv() {
  if (cookie) {
    cookieArr = cookie.split('@').filter(Boolean);
  }
  console.log(`共 ${cookieArr.length} 个账号`);
}


// 通知
async function sendMsg(message) {
  if (!message) return;
  if (Notify > 0) {
    $.msg($.name, '', message);
  } else {
    console.log(message);
  }
}


// 脱敏
function hideSensitiveData(str, head, tail) {
  if (!str || str.length <= head + tail) return '***';
  return str.slice(0, head) + '***' + str.slice(-tail);
}


function debug(data, label) {
  if ($.is_debug === 'true') {
    console.log(`${label}: ${typeof data === 'string' ? data.slice(0, 500) : $.toStr(data)}`);
  }
}

function Env(t, e) { class s { constructor(t) { this.env = t } send(t, e = "GET") { t = "string" == typeof t ? { url: t } : t; let s = this.get; return "POST" === e && (s = this.post), new Promise((e, i) => { s.call(this, t, (t, s, r) => { t ? i(t) : e(s) }) }) } get(t) { return this.send.call(this.env, t) } post(t) { return this.send.call(this.env, t, "POST") } } return new class { constructor(t, e) { this.name = t, this.http = new s(this), this.data = null, this.dataFile = "box.dat", this.logs = [], this.isMute = !1, this.isNeedRewrite = !1, this.logSeparator = "\n", this.encoding = "utf-8", this.startTime = (new Date).getTime(), Object.assign(this, e), this.log("", `\ud83d\udd14${this.name}, \u5f00\u59cb!`) } isNode() { return "undefined" != typeof module && !!module.exports } isQuanX() { return "undefined" != typeof $task } isSurge() { return "undefined" != typeof $httpClient && "undefined" == typeof $loon } isLoon() { return "undefined" != typeof $loon } isShadowrocket() { return "undefined" != typeof $rocket } isStash() { return "undefined" != typeof $environment && $environment["stash-version"] } toObj(t, e = null) { try { return JSON.parse(t) } catch { return e } } toStr(t, e = null) { try { return JSON.stringify(t) } catch { return e } } getjson(t, e) { let s = e; const i = this.getdata(t); if (i) try { s = JSON.parse(this.getdata(t)) } catch { } return s } setjson(t, e) { try { return this.setdata(JSON.stringify(t), e) } catch { return !1 } } getScript(t) { return new Promise(e => { this.get({ url: t }, (t, s, i) => e(i)) }) } runScript(t, e) { return new Promise(s => { let i = this.getdata("@chavy_boxjs_userCfgs.httpapi"); i = i ? i.replace(/\n/g, "").trim() : i; let r = this.getdata("@chavy_boxjs_userCfgs.httpapi_timeout"); r = r ? 1 * r : 20, r = e && e.timeout ? e.timeout : r; const [o, a] = i.split("@"), n = { url: `http://${a}/v1/scripting/evaluate`, body: { script_text: t, mock_type: "cron", timeout: r }, headers: { "X-Key": o, Accept: "*/*" } }; this.post(n, (t, e, i) => s(i)) }).catch(t => this.logErr(t)) } loaddata() { if (!this.isNode()) return {}; { this.fs = this.fs ? this.fs : require("fs"), this.path = this.path ? this.path : require("path"); const t = this.path.resolve(this.dataFile), e = this.path.resolve(process.cwd(), this.dataFile), s = this.fs.existsSync(t), i = !s && this.fs.existsSync(e); if (!s && !i) return {}; { const i = s ? t : e; try { return JSON.parse(this.fs.readFileSync(i)) } catch (t) { return {} } } } } writedata() { if (this.isNode()) { this.fs = this.fs ? this.fs : require("fs"), this.path = this.path ? this.path : require("path"); const t = this.path.resolve(this.dataFile), e = this.path.resolve(process.cwd(), this.dataFile), s = this.fs.existsSync(t), i = !s && this.fs.existsSync(e), r = JSON.stringify(this.data); s ? this.fs.writeFileSync(t, r) : i ? this.fs.writeFileSync(e, r) : this.fs.writeFileSync(t, r) } } lodash_get(t, e, s) { const i = e.replace(/\[(\d+)\]/g, ".$1").split("."); let r = t; for (const t of i) if (r = Object(r)[t], void 0 === r) return s; return r } lodash_set(t, e, s) { return Object(t) !== t ? t : (Array.isArray(e) || (e = e.toString().match(/[^.[\]]+/g) || []), e.slice(0, -1).reduce((t, s, i) => Object(t[s]) === t[s] ? t[s] : t[s] = Math.abs(e[i + 1]) >> 0 == +e[i + 1] ? [] : {}, t)[e[e.length - 1]] = s, t) } getdata(t) { let e = this.getval(t); if (/^@/.test(t)) { const [, s, i] = /^@(.*?)\.(.*?)$/.exec(t), r = s ? this.getval(s) : ""; if (r) try { const t = JSON.parse(r); e = t ? this.lodash_get(t, i, "") : e } catch (t) { e = "" } } return e } setdata(t, e) { let s = !1; if (/^@/.test(e)) { const [, i, r] = /^@(.*?)\.(.*?)$/.exec(e), o = this.getval(i), a = i ? "null" === o ? null : o || "{}" : "{}"; try { const e = JSON.parse(a); this.lodash_set(e, r, t), s = this.setval(JSON.stringify(e), i) } catch (e) { const o = {}; this.lodash_set(o, r, t), s = this.setval(JSON.stringify(o), i) } } else s = this.setval(t, e); return s } getval(t) { return this.isSurge() || this.isLoon() ? $persistentStore.read(t) : this.isQuanX() ? $prefs.valueForKey(t) : this.isNode() ? (this.data = this.loaddata(), this.data[t]) : this.data && this.data[t] || null } setval(t, e) { return this.isSurge() || this.isLoon() ? $persistentStore.write(t, e) : this.isQuanX() ? $prefs.setValueForKey(t, e) : this.isNode() ? (this.data = this.loaddata(), this.data[e] = t, this.writedata(), !0) : this.data && this.data[e] || null } initGotEnv(t) { this.got = this.got ? this.got : require("got"), this.cktough = this.cktough ? this.cktough : require("tough-cookie"), this.ckjar = this.ckjar ? this.ckjar : new this.cktough.CookieJar, t && (t.headers = t.headers ? t.headers : {}, void 0 === t.headers.Cookie && void 0 === t.cookieJar && (t.cookieJar = this.ckjar)) } get(t, e = (() => { })) { if (t.headers && (delete t.headers["Content-Type"], delete t.headers["Content-Length"]), this.isSurge() || this.isLoon()) this.isSurge() && this.isNeedRewrite && (t.headers = t.headers || {}, Object.assign(t.headers, { "X-Surge-Skip-Scripting": !1 })), $httpClient.get(t, (t, s, i) => { !t && s && (s.body = i, s.statusCode = s.status ? s.status : s.statusCode, s.status = s.statusCode), e(t, s, i) }); else if (this.isQuanX()) this.isNeedRewrite && (t.opts = t.opts || {}, Object.assign(t.opts, { hints: !1 })), $task.fetch(t).then(t => { const { statusCode: s, statusCode: i, headers: r, body: o } = t; e(null, { status: s, statusCode: i, headers: r, body: o }, o) }, t => e(t && t.error || "UndefinedError")); else if (this.isNode()) { let s = require("iconv-lite"); this.initGotEnv(t), this.got(t).on("redirect", (t, e) => { try { if (t.headers["set-cookie"]) { const s = t.headers["set-cookie"].map(this.cktough.Cookie.parse).toString(); s && this.ckjar.setCookieSync(s, null), e.cookieJar = this.ckjar } } catch (t) { this.logErr(t) } }).then(t => { const { statusCode: i, statusCode: r, headers: o, rawBody: a } = t, n = s.decode(a, this.encoding); e(null, { status: i, statusCode: r, headers: o, rawBody: a, body: n }, n) }, t => { const { message: i, response: r } = t; e(i, r, r && s.decode(r.rawBody, this.encoding)) }) } } post(t, e = (() => { })) { const s = t.method ? t.method.toLocaleLowerCase() : "post"; if (t.body && t.headers && !t.headers["Content-Type"] && (t.headers["Content-Type"] = "application/x-www-form-urlencoded"), t.headers && delete t.headers["Content-Length"], this.isSurge() || this.isLoon()) this.isSurge() && this.isNeedRewrite && (t.headers = t.headers || {}, Object.assign(t.headers, { "X-Surge-Skip-Scripting": !1 })), $httpClient[s](t, (t, s, i) => { !t && s && (s.body = i, s.statusCode = s.status ? s.status : s.statusCode, s.status = s.statusCode), e(t, s, i) }); else if (this.isQuanX()) t.method = s, this.isNeedRewrite && (t.opts = t.opts || {}, Object.assign(t.opts, { hints: !1 })), $task.fetch(t).then(t => { const { statusCode: s, statusCode: i, headers: r, body: o } = t; e(null, { status: s, statusCode: i, headers: r, body: o }, o) }, t => e(t && t.error || "UndefinedError")); else if (this.isNode()) { let i = require("iconv-lite"); this.initGotEnv(t); const { url: r, ...o } = t; this.got[s](r, o).then(t => { const { statusCode: s, statusCode: r, headers: o, rawBody: a } = t, n = i.decode(a, this.encoding); e(null, { status: s, statusCode: r, headers: o, rawBody: a, body: n }, n) }, t => { const { message: s, response: r } = t; e(s, r, r && i.decode(r.rawBody, this.encoding)) }) } } time(t, e = null) { const s = e ? new Date(e) : new Date; let i = { "M+": s.getMonth() + 1, "d+": s.getDate(), "H+": s.getHours(), "m+": s.getMinutes(), "s+": s.getSeconds(), "q+": Math.floor((s.getMonth() + 3) / 3), S: s.getMilliseconds() }; /(y+)/.test(t) && (t = t.replace(RegExp.$1, (s.getFullYear() + "").substr(4 - RegExp.$1.length))); for (let e in i) new RegExp("(" + e + ")").test(t) && (t = t.replace(RegExp.$1, 1 == RegExp.$1.length ? i[e] : ("00" + i[e]).substr(("" + i[e]).length))); return t } msg(e = t, s = "", i = "", r) { const o = t => { if (!t) return t; if ("string" == typeof t) return this.isLoon() ? t : this.isQuanX() ? { "open-url": t } : this.isSurge() ? { url: t } : void 0; if ("object" == typeof t) { if (this.isLoon()) { let e = t.openUrl || t.url || t["open-url"], s = t.mediaUrl || t["media-url"]; return { openUrl: e, mediaUrl: s } } if (this.isQuanX()) { let e = t["open-url"] || t.url || t.openUrl, s = t["media-url"] || t.mediaUrl, i = t["update-pasteboard"] || t.updatePasteboard; return { "open-url": e, "media-url": s, "update-pasteboard": i } } if (this.isSurge()) { let e = t.url || t.openUrl || t["open-url"]; return { url: e } } } }; if (this.isMute || (this.isSurge() || this.isLoon() ? $notification.post(e, s, i, o(r)) : this.isQuanX() && $notify(e, s, i, o(r))), !this.isMuteLog) { let t = ["", "==============\ud83d\udce3\u7cfb\u7edf\u901a\u77e5\ud83d\udce3=============="]; t.push(e), s && t.push(s), i && t.push(i), console.log(t.join("\n")), this.logs = this.logs.concat(t) } } log(...t) { t.length > 0 && (this.logs = [...this.logs, ...t]), console.log(t.join(this.logSeparator)) } logErr(t, e) { const s = !this.isSurge() && !this.isQuanX() && !this.isLoon(); s ? this.log("", `\u2757\ufe0f${this.name}, \u9519\u8bef!`, t.stack) : this.log("", `\u2757\ufe0f${this.name}, \u9519\u8bef!`, t) } wait(t) { return new Promise(e => setTimeout(e, t)) } done(t = {}) { const e = (new Date).getTime(), s = (e - this.startTime) / 1e3; this.log("", `\ud83d\udd14${this.name}, \u7ed3\u675f! \ud83d\udd5b ${s} \u79d2`), this.log(), this.isSurge() || this.isQuanX() || this.isLoon() ? $done(t) : this.isNode() && process.exit(1) } }(t, e) }
