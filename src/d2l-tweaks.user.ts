// ==UserScript==
// @name         D2L Tweaks
// @namespace    https://github.com/chrismooredev/d2l-tweaks
// @version      0.11
// @description  Add QoL changes to D2L's user interface
// @author       Chris Moore
// @license      Unlicense
// @include      https://*.edu/d2l/*
// @grant        none
// @updateUrl    https://raw.githubusercontent.com/chrismooredev/d2l-tweaks/master/d2l-tweaks.user.js
// ==/UserScript==

// D2L rest api docs
// https://docs.valence.desire2learn.com/res/content.html

/// <reference path="./d2l-globals.d.ts" />

/* Config */
const MAKE_NATIVE_ON_LOAD = true;
const OFFICE_DOCUMENTS_DIRECT_VIEW_USES_EXTENSION = false;

/* Code */
// Ensure the page we're on is a valid D2L page.
// If your institution doesn't match, please submit a PR adding a generic check for yours.
let url = newURL(document.location);

if (url.protocol != 'https:' || !url.host.endsWith('.edu') || !url.pathname.startsWith('/d2l')) {
	throw new Error(`Bad host for D2L Script (exiting via exception): '${url.host}'`);
}

const CAPABILITIES: Capabilities = initCapabilities();

(async function () {
	'use strict';

	if (!withinIframe()) {
		suggestHTML5VideoKeyboardShortcuts();
		suggestOfficeEditing();
		let csstweaks = getCsstweaks();

		try {
			let ptype = getPageType();
			console.log("D2L Tweaks: found page of type ", ptype.type);
			if(ptype.type == "content") {
				csstweaks.content();

				let contentPage = new ContentPage(ptype.class, ptype.asset);
				console.log("Content page: ", contentPage);
				if(MAKE_NATIVE_ON_LOAD)
					contentPage.normalizeContent();
				contentPage.addHeaderButtons();

			} else if(ptype.type == "content_toc") {
				csstweaks.content_toc();

				// The TOC swaps chapters without navigation, so watch for new topic links.
				const TOPIC_LINK_SEL = '.d2l-page-main a.d2l-link:not(.d2l-hidden, [role])[title$=" - Page"]';
				const handled = new WeakSet<Element>();
				const scan = () => {
					for (const a of Array.from(document.querySelectorAll<HTMLAnchorElement>(TOPIC_LINK_SEL))) {
						if (handled.has(a)) continue;
						handled.add(a);
						injectVideoIntoTopicHeading(a);
					}
				};
				scan();
				new MutationObserver(scan).observe(document.body, { childList: true, subtree: true });

			} else {
				console.warn("[D2L Tweaks] Unknown page type.");
			}
		} catch (e) {
			console.error("Error occured in userscript", e);
			//alert("Error occured in D2L bettering userscript, error in console.");
		}
	}
})();
