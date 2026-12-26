const state = { dots: [], selected: null, view: "dot", status: {}, runs: [] }

const $ = (id) => document.getElementById(id)

function h(tag, attrs = {}, ...children) {
	const el = document.createElement(tag)
	for (const [key, value] of Object.entries(attrs)) {
		if (value === undefined || value === null || value === false) continue
		if (key.startsWith("on")) el.addEventListener(key.slice(2), value)
		else if (key === "className") el.className = value
		else el.setAttribute(key, value === true ? "" : String(value))
	}
	for (const child of children.flat(Infinity)) {
		if (child === null || child === undefined || child === false) continue
		el.append(child instanceof Node ? child : document.createTextNode(String(child)))
	}
	return el
}

async function api(path, options = {}) {
	const res = await fetch(`/api/${path}`, {
		...options,
		headers: { "Content-Type": "application/json" },
		body: options.body === undefined ? undefined : JSON.stringify(options.body),
	})
	const body = await res.json().catch(() => ({}))
	if (!res.ok) throw new Error(body.error ?? `HTTP ${res.status}`)
	return body
}

const schedule = (dot) => {
	if (dot.everyMinutes === null) return "manual"
	if (dot.everyMinutes % 1440 === 0) return `every ${dot.everyMinutes / 1440} d`
	if (dot.everyMinutes % 60 === 0) return `every ${dot.everyMinutes / 60} h`
	return `every ${dot.everyMinutes} min`
}

const ago = (iso) => {
	if (!iso) return "never"
	const s = Math.round((Date.now() - new Date(iso).getTime()) / 1000)
	if (s < 60) return "just now"
	if (s < 3600) return `${Math.round(s / 60)} min ago`
	if (s < 86400) return `${Math.round(s / 3600)} h ago`
	return new Date(iso).toLocaleDateString()
}

const isBusy = (id) => state.status.running === id || (state.status.queued ?? []).includes(id)

function renderStatus() {
	const s = state.status
	const parts = [`model ${s.model ?? "?"}`]
	if (s.running) parts.push(`working: ${state.dots.find((d) => d.id === s.running)?.name ?? "…"}`)
	if (s.queued?.length) parts.push(`${s.queued.length} waiting`)
	$("status").replaceChildren(
		parts.join(" · "),
		s.hasApiKey === false ? h("span", { className: "warn" }, " · model not reachable (LM Studio)") : ""
	)
	$("unread").hidden = !s.unread
	$("unread").textContent = s.unread ?? ""
	renderReviews()
	const waiting = s.waiting ?? []
	$("waiting").hidden = waiting.length === 0
	$("waiting").replaceChildren(
		...waiting.map((w) =>
			h(
				"div",
				{ className: "wait-item" },
				h("span", {}, h("strong", {}, `${state.dots.find((d) => d.id === w.dotId)?.name ?? "A dot"} needs you: `), w.reason),
				h("button", { type: "button", className: "primary", onclick: () => api(`dots/${w.dotId}/resume`, { method: "POST", body: {} }) }, "Done, continue")
			)
		)
	)
}

function renderReviews() {
	const reviews = state.status.reviews ?? []
	const decide = (id, action) => api(`reviews/${id}/${action}`, { method: "POST", body: {} })
	$("reviews").hidden = reviews.length === 0
	$("reviews").replaceChildren(
		...reviews.map((r) =>
			h(
				"div",
				{ className: "wait-item" },
				h(
					"span",
					{},
					h("strong", {}, `${r.company} — ${r.title} `),
					h("a", { href: r.url, target: "_blank", rel: "noreferrer" }, r.url),
					r.note ? ` · ${r.note}` : ""
				),
				h("button", { type: "button", className: "primary", onclick: () => decide(r.id, "approve") }, "Approve and apply"),
				h("button", { type: "button", onclick: () => decide(r.id, "reject") }, "Reject")
			)
		)
	)
}

function renderList() {
	$("dot-list").replaceChildren(
		...state.dots.map((dot) =>
			h(
				"li",
				{},
				h(
					"button",
					{
						type: "button",
						className: state.view === "dot" && state.selected === dot.id ? "active" : "",
						onclick: () => select(dot.id),
					},
					h("span", { className: `pip ${isBusy(dot.id) ? "busy" : dot.enabled ? "on" : ""}` }),
					h("span", {}, h("span", { className: "name" }, dot.name), h("span", { className: "meta" }, `${dot.enabled ? schedule(dot) : "paused"} · ${ago(dot.lastRunAt)}`))
				)
			)
		)
	)
}

function renderRun(run) {
	const when = `${new Date(run.startedAt).toLocaleString()} · ${run.trigger}`
	const answer =
		run.status === "running"
			? h("div", { className: "bubble busy" }, "Working…")
			: run.status === "error"
				? h("div", { className: "bubble err" }, run.error ?? "Error")
				: h("div", { className: "bubble" }, run.output ?? "")
	return h(
		"div",
		{ className: "run" },
		h("div", { className: "when" }, when),
		run.input ? h("div", { className: "bubble user" }, run.input) : null,
		answer,
		run.steps.length
			? h(
					"details",
					{ className: "steps" },
					h("summary", {}, `${run.steps.length} tool step${run.steps.length > 1 ? "s" : ""}`),
					run.steps.map((step) => [h("div", {}, `${step.tool}(${step.args})`), h("pre", {}, step.result)])
				)
			: null
	)
}

function renderDot() {
	const dot = state.dots.find((d) => d.id === state.selected)
	if (!dot) {
		$("main").replaceChildren(
			h(
				"div",
				{ className: "empty" },
				h("h2", {}, "Your dots"),
				h("p", {}, "A dot is a small agent with one goal. It works alone, on a schedule or when you ask, and reports back."),
				h("button", { className: "primary", type: "button", onclick: () => openEditor() }, "Create a dot")
			)
		)
		return
	}
	const memory = h("textarea", { rows: 6, maxlength: 6000 })
	memory.value = dot.memory
	const input = h("textarea", { rows: 2, placeholder: `Message ${dot.name}…  (Enter to send, Shift+Enter for a new line)` })
	const send = async () => {
		const message = input.value.trim()
		if (!message) return
		input.value = ""
		await api(`dots/${dot.id}/run`, { method: "POST", body: { message } })
		await loadRuns()
	}
	input.addEventListener("keydown", (event) => {
		if (event.key === "Enter" && !event.shiftKey) {
			event.preventDefault()
			void send()
		}
	})
	const timeline = h(
		"div",
		{ className: "timeline", id: "timeline" },
		state.runs.length ? [...state.runs].reverse().map(renderRun) : h("p", { className: "empty" }, "No runs yet. Press Run now or write a message."),
		isBusy(dot.id) && !state.runs.some((r) => r.status === "running") ? h("div", { className: "bubble busy" }, "Waiting in queue…") : null
	)
	$("main").replaceChildren(
		h(
			"section",
			{ className: "dot-head" },
			h("h1", {}, dot.name),
			h("button", { type: "button", onclick: () => api(`dots/${dot.id}/run`, { method: "POST", body: {} }).then(loadRuns), disabled: isBusy(dot.id) }, "Run now"),
			h("button", { type: "button", onclick: () => api(`dots/${dot.id}`, { method: "PATCH", body: { enabled: !dot.enabled } }).then(loadDots) }, dot.enabled ? "Pause" : "Resume"),
			h("button", { type: "button", onclick: () => openEditor(dot) }, "Edit"),
			h(
				"button",
				{
					type: "button",
					className: "danger",
					onclick: async () => {
						if (!confirm(`Delete "${dot.name}" and its history?`)) return
						await api(`dots/${dot.id}`, { method: "DELETE" })
						state.selected = null
						await loadDots()
					},
				},
				"Delete"
			),
			h("p", { className: "goal" }, `${schedule(dot)}${dot.enabled ? "" : " (paused)"} — ${dot.goal}`),
			h(
				"details",
				{},
				h("summary", {}, "Memory"),
				memory,
				h("button", { type: "button", onclick: () => api(`dots/${dot.id}`, { method: "PATCH", body: { memory: memory.value } }).then(loadDots) }, "Save memory")
			)
		),
		timeline,
		h("div", { className: "composer" }, input, h("button", { className: "primary", type: "button", onclick: send }, "Send"))
	)
	timeline.scrollTop = timeline.scrollHeight
}

async function renderInbox() {
	const items = await api("inbox")
	$("main").replaceChildren(
		h(
			"section",
			{ className: "inbox" },
			h("div", { className: "inbox-head" }, h("h1", {}, "Inbox"), h("button", { type: "button", onclick: () => api("inbox/read", { method: "POST", body: {} }).then(renderInbox) }, "Mark all read")),
			items.length
				? items.map((item) =>
						h(
							"div",
							{ className: `item ${item.read ? "" : "unread"}`, onclick: () => !item.read && api(`inbox/${item.id}/read`, { method: "POST", body: {} }).then(renderInbox) },
							h("div", { className: "meta" }, `${item.dotName} · ${new Date(item.createdAt).toLocaleString()}`),
							h("strong", {}, item.title),
							h("p", {}, item.body)
						)
					)
				: h("p", { className: "empty" }, "Nothing here yet. Dots put news here when they use notify.")
		)
	)
}

function render() {
	renderStatus()
	renderList()
	if (state.view === "inbox") void renderInbox()
	else renderDot()
}

async function loadDots() {
	state.dots = await api("dots")
	if (state.selected && !state.dots.some((d) => d.id === state.selected)) state.selected = null
	if (!state.selected && state.dots[0]) {
		state.selected = state.dots[0].id
		await loadRuns(false)
	}
	render()
}

async function loadRuns(draw = true) {
	state.runs = state.selected ? await api(`dots/${state.selected}/runs`) : []
	if (draw) render()
}

async function select(id) {
	state.view = "dot"
	state.selected = id
	await loadRuns()
}

function openEditor(dot) {
	const form = $("editor-form")
	$("editor-title").textContent = dot ? `Edit ${dot.name}` : "New dot"
	$("editor-error").hidden = true
	form.name.value = dot?.name ?? ""
	form.goal.value = dot?.goal ?? ""
	const every = dot ? String(dot.everyMinutes ?? "") : "60"
	if (![...form.every.options].some((o) => o.value === every)) form.every.append(h("option", { value: every }, `Every ${every} minutes`))
	form.every.value = every
	form.enabled.checked = dot?.enabled ?? true
	form.toolset.value = dot?.toolset ?? "basic"
	form.dataset.id = dot?.id ?? ""
	$("editor").showModal()
}

$("editor-form").addEventListener("submit", async (event) => {
	event.preventDefault()
	const form = event.currentTarget
	const body = {
		name: form.name.value,
		goal: form.goal.value,
		everyMinutes: form.every.value ? Number(form.every.value) : null,
		enabled: form.enabled.checked,
		toolset: form.toolset.value,
	}
	try {
		const saved = form.dataset.id ? await api(`dots/${form.dataset.id}`, { method: "PATCH", body }) : await api("dots", { method: "POST", body })
		$("editor").close()
		state.selected = saved.id
		state.view = "dot"
		await loadDots()
		await loadRuns()
	} catch (error) {
		$("editor-error").textContent = error.message
		$("editor-error").hidden = false
	}
})
$("editor-cancel").addEventListener("click", () => $("editor").close())
$("new-dot").addEventListener("click", () => openEditor())
$("home").addEventListener("click", () => {
	state.view = "dot"
	render()
})
$("inbox-btn").addEventListener("click", () => {
	state.view = "inbox"
	render()
})

const events = new EventSource("/api/events")
events.addEventListener("status", (event) => {
	const previous = state.status
	state.status = JSON.parse(event.data)
	if (previous.running !== state.status.running && state.view === "dot") void loadRuns()
	else if (state.view === "inbox" && previous.unread !== state.status.unread) render()
	else {
		renderStatus()
		renderList()
	}
})
events.addEventListener("run", async (event) => {
	const run = JSON.parse(event.data)
	await loadDots()
	if (run.dotId === state.selected && state.view === "dot") await loadRuns()
})
events.addEventListener("dots", () => void loadDots())

if ("serviceWorker" in navigator) void navigator.serviceWorker.register("/sw.js")
setInterval(renderList, 60_000)
void loadDots()
