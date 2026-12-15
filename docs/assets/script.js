// Keep link text stationary; only existing directional arrows move.
document.addEventListener('DOMContentLoaded', () => {
  // Quarto's toggle is a button; its menu role hides that semantic from some
  // screen readers. Bootstrap continues to manage aria-expanded on the button.
  document.querySelectorAll('button.navbar-toggler[role="menu"]').forEach(button => button.removeAttribute('role'));
  // Quarto places before-body includes inside main; move the native skip link
  // before its generated navbar so it is the first keyboard stop.
  const skip = document.querySelector('.site-skip-link');
  const main = document.getElementById('quarto-document-content');
  if (skip && main) {
    document.body.prepend(skip);
    main.setAttribute('tabindex', '-1');
    skip.addEventListener('click', () => main.focus({preventScroll: true}));
  }
  document.querySelectorAll('.link-arrow').forEach(arrow => {
    if (arrow.textContent.trim() === '↗') arrow.classList.add('link-arrow--external');
  });
  document.querySelectorAll('a').forEach(link => {
    const existingArrow = link.querySelector('.link-arrow');
    if (existingArrow) {
      const previous = existingArrow.previousSibling;
      if (previous?.nodeType === Node.TEXT_NODE) previous.textContent = previous.textContent.replace(/\s+$/, '\u00a0');
      return;
    }
    const walker = document.createTreeWalker(link, NodeFilter.SHOW_TEXT);
    let node;
    while ((node = walker.nextNode())) {
      const match = node.textContent.match(/([→↗])\s*$/);
      if (!match) continue;
      const arrow = document.createElement('span');
      arrow.className = 'link-arrow' + (match[1] === '↗' ? ' link-arrow--external' : '');
      arrow.setAttribute('aria-hidden', 'true');
      arrow.textContent = match[1];
      const fragment = document.createDocumentFragment();
      fragment.append(document.createTextNode(node.textContent.slice(0, match.index).replace(/\s+$/, '\u00a0')), arrow);
      node.replaceWith(fragment);
      link.classList.add('action-link');
      break;
    }
  });
});

// A single scrollspy follows section headings beneath the sticky index.
document.addEventListener('DOMContentLoaded', () => {
  const nav = document.querySelector('.section-nav');
  if (!nav) return;
  const entries = [...nav.querySelectorAll('a[href]')].filter(link => link.origin === location.origin && link.pathname === location.pathname && link.hash).map(link => ({
    link, section: document.getElementById(decodeURIComponent(link.hash.slice(1)))
  })).filter(entry => entry.section);
  if (!entries.length) return;
  let pending = false;
  const update = () => {
    pending = false;
    const rootStyle = getComputedStyle(document.documentElement);
    const top = parseFloat(rootStyle.getPropertyValue('--nav-height')) || 0;
    // Include Quarto's section anchor clearance when deciding which heading leads.
    const boundary = Math.max(top + nav.offsetHeight, parseFloat(rootStyle.scrollPaddingTop) || 0) + 24;
    const atEnd = window.scrollY > 0 && window.scrollY + innerHeight >= document.documentElement.scrollHeight - 2;
    let current = 0;
    entries.forEach(({section}, i) => { if (section.getBoundingClientRect().top <= boundary) current = i; });
    if (atEnd) current = entries.length - 1;
    entries.forEach(({link}, i) => i === current ? link.setAttribute('aria-current', 'location') : link.removeAttribute('aria-current'));
  };
  const schedule = () => { if (!pending) { pending = true; requestAnimationFrame(update); } };
  const measure = () => {
    document.documentElement.style.setProperty('--section-nav-height', `${nav.offsetHeight + 16}px`);
    schedule();
  };
  new ResizeObserver(measure).observe(nav);
  window.addEventListener('scroll', schedule, {passive: true});
  window.addEventListener('resize', measure);
  window.addEventListener('hashchange', schedule);
  document.fonts.ready.then(() => {
    measure();
    const target = location.hash && document.getElementById(decodeURIComponent(location.hash.slice(1)));
    if (target) requestAnimationFrame(() => target.scrollIntoView({block: 'start', behavior: 'instant'}));
  });
  measure();
});

// Small progressive enhancements; Quarto owns navigation, search, and filtering.
document.addEventListener("DOMContentLoaded", () => {
  document.querySelectorAll("[data-copyright]").forEach(el => {
    el.textContent = `© ${new Date().getFullYear()} Stephen Salerno`;
  });
  const categories = document.querySelector('.quarto-listing-category');
  const listing = document.querySelector('main .quarto-listing');
  if (categories && listing) {
    categories.setAttribute('aria-label', 'Filter by category');
    listing.before(categories);
  }
  document.querySelectorAll(".quarto-listing-category .category, .listing-category[onclick]").forEach(el => {
    el.setAttribute("tabindex", "0");
    el.setAttribute("role", "button");
    el.addEventListener("keydown", event => {
      if (event.key === "Enter" || event.key === " ") {
        event.preventDefault();
        el.click();
      }
    });
  });
  document.querySelectorAll('.quarto-post, .quarto-grid-item').forEach(item => {
    const title = item.querySelector('.listing-title')?.textContent.trim();
    if (title) item.querySelectorAll('img:not([alt]), img[alt=""]').forEach(img => img.alt = title);
  });
  const syncCategoryState = () => document.querySelectorAll('.quarto-listing-category .category').forEach(el => {
    el.setAttribute('aria-pressed', String(el.classList.contains('active')));
  });
  if (categories) {
    new MutationObserver(syncCategoryState).observe(categories, {subtree: true, attributes: true, attributeFilter: ['class']});
    syncCategoryState();
  }
  document.querySelectorAll("iframe:not([title])").forEach(el => {
    el.title = el.src.includes("youtube") ? "Community initiative video" : "Presentation document";
  });
});

// Reuse Quarto's native category filters and listing model.
document.addEventListener('DOMContentLoaded', () => {
  const software = document.querySelector('.software-list');
  const categories = document.querySelector('.quarto-listing-category');
  if (software) {
    // Reuse Quarto's native inputs and listeners inside its listing container.
    const listing = software.closest('.quarto-listing');
    const actions = listing.querySelector('.listing-actions-group');
    const controls = document.createElement('div');
    controls.className = 'software-controls';
    controls.setAttribute('role', 'group');
    controls.setAttribute('aria-label', 'Browse software');
    listing.prepend(controls);
    if (actions) {
      controls.append(actions);
      const search = actions.querySelector('input.search');
      if (search) {
        search.setAttribute('aria-label', 'Filter software projects');
        search.placeholder = 'Filter projects';
      }
      const searchLabel = actions.querySelector('.quarto-listing-filter .input-group-text');
      if (search && searchLabel) {
        search.id ||= `${listing.id}-search`;
        const label = document.createElement('label');
        label.className = searchLabel.className;
        label.htmlFor = search.id;
        label.textContent = 'Search';
        searchLabel.replaceWith(label);
      }
    }
    const count = document.createElement('p');
    count.className = 'software-count';
    count.setAttribute('role', 'status');
    count.setAttribute('aria-live', 'polite');
    controls.insertBefore(count, actions || null);
    const model = window['quarto-listings']?.[listing.id];
    const updateCount = () => {
      const total = model ? model.items.length : software.querySelectorAll('.software-project').length;
      const shown = model ? model.matchingItems.length : total;
      count.textContent = shown === total ? `${total} projects` : `${shown} of ${total} projects`;
      // Quarto's List.js model owns filtering; place only its visible items on
      // consecutive lattice coordinates so searches never leave empty cells.
      const visible = model ? model.visibleItems.map(item => item.elm) : [...software.children];
      visible.forEach((element, index) => {
        element.style.setProperty('--software-row', Math.floor(index / 2));
        element.dataset.side = index % 2 ? 'right' : 'left';
        element.dataset.stagger = Math.floor(index / 2) % 2 ? 'odd' : 'even';
      });
      software.style.setProperty('--software-rows', Math.ceil(visible.length / 2));
      software.dataset.ready = 'true';
      software.dataset.visible = String(visible.length);
      const empty = listing.querySelector('.software-empty');
      if (empty) empty.hidden = shown !== 0;
    };
    if (model) model.on('updated', updateCount);
    updateCount();
  }

  // Native disclosures own keyboard behavior; these helpers support links and find.
  const years = [...document.querySelectorAll('details.year-group')];
  const expand = document.querySelector('.expand-years');
  if (!years.length) return;
  const sync = () => {
    if (!expand) return;
    const visible = years.filter(year => !year.hidden);
    const allOpen = visible.length > 0 && visible.every(year => year.open);
    expand.textContent = allOpen ? 'Collapse all years' : 'Expand all years';
    expand.setAttribute('aria-expanded', String(allOpen));
  };
  expand?.addEventListener('click', () => {
    const visible = years.filter(year => !year.hidden);
    const open = !visible.every(year => year.open);
    visible.forEach(year => year.open = open);
    sync();
  });
  years.forEach(year => year.addEventListener('toggle', sync));
  const revealTarget = () => {
    let id;
    try { id = decodeURIComponent(location.hash.slice(1)); } catch { return; }
    const target = document.getElementById(id);
    const year = target?.closest('details.year-group');
    if (year) {
      year.open = true;
      requestAnimationFrame(() => target.scrollIntoView({block: 'start'}));
    }
    // Search engines and Quarto may link with browser text fragments.
    if (location.hash.includes(':~:text=')) years.forEach(year => year.open = true);
  };
  window.addEventListener('hashchange', revealTarget);
  document.addEventListener('keydown', event => {
    if ((event.ctrlKey || event.metaKey) && event.key.toLowerCase() === 'f') {
      years.forEach(year => year.open = true);
    }
  });
  window.addEventListener('beforeprint', () => years.forEach(year => year.open = true));
  revealTarget();
  sync();
});

// Shared collection browsing: filter full records, retain native year disclosures.
document.addEventListener('DOMContentLoaded', () => {
  document.querySelectorAll('.filterable-index').forEach(index => {
    const cards = [...index.querySelectorAll(index.dataset.indexItem)];
    const groups = [...index.querySelectorAll('.year-group')];
    const defaults = new Map(groups.map(group => [group, group.open]));
    const query = index.querySelector('[data-index-query]');
    const type = index.querySelector('[data-index-type-filter]');
    const count = index.querySelector('.index-count');
    const empty = index.querySelector('.index-empty');
    const noun = count?.textContent.trim().replace(/^\d+\s*/, '') || 'entries';
    const normalize = text => text.normalize('NFKD').replace(/[\u0300-\u036f]/g, '').toLowerCase();
    const apply = () => {
      const terms = normalize(query?.value.trim() || '').split(/\s+/).filter(Boolean);
      const category = type?.value || '';
      const filtering = terms.length > 0 || category !== '';
      let shown = 0;
      cards.forEach(card => {
        const text = normalize(card.dataset.indexSearch || card.textContent);
        card.hidden = !terms.every(term => text.includes(term)) || !!(category && card.dataset.indexType !== category);
        if (!card.hidden) shown++;
      });
      groups.forEach(group => {
        group.hidden = ![...group.querySelectorAll(index.dataset.indexItem)].some(card => !card.hidden);
        group.open = filtering ? !group.hidden : defaults.get(group);
      });
      index.querySelectorAll('.year-index a').forEach(link => {
        link.hidden = !!document.getElementById(link.hash.slice(1))?.closest('.year-group')?.hidden;
      });
      if (count) count.textContent = filtering ? `${shown} of ${cards.length} ${noun}` : `${cards.length} ${noun}`;
      if (empty) empty.hidden = shown !== 0;
      const tools = index.querySelector('.year-tools');
      if (tools) tools.hidden = filtering;
    };
    query?.addEventListener('input', apply);
    type?.addEventListener('change', apply);
    apply();
  });

  // Use the same CSS header offset once, as on the homepage section index.
  document.querySelectorAll('.editorial-index a, .year-index a, a[href$="#ingredients"], .workshops-page a[href$="#workshop-collection"], .workshops-page a[href$="#workshop-history"]').forEach(link => {
    if (link.origin !== location.origin || link.pathname !== location.pathname) return;
    link.addEventListener('click', event => {
      if (event.button !== 0 || event.metaKey || event.ctrlKey || event.shiftKey || event.altKey) return;
      const target = document.getElementById(decodeURIComponent(link.hash.slice(1)));
      if (!target) return;
      event.preventDefault();
      const group = target.closest('details.year-group');
      if (group) group.open = true;
      history.pushState(null, '', link.hash);
      target.scrollIntoView({block: 'start', behavior: matchMedia('(prefers-reduced-motion: reduce)').matches ? 'instant' : 'smooth'});
      target.setAttribute('tabindex', '-1');
      target.focus({preventScroll: true});
    });
  });

  const path = location.pathname;
  const parent = path.includes('/content/presentations/workshops') ? [...document.querySelectorAll('#quarto-header a.nav-link')].find(a => new URL(a.href).pathname.endsWith('/content/presentations/workshops.html')) :
    path.includes('/content/presentations/') ? document.getElementById('nav-menu-talks') :
    path.includes('/content/research/') ? document.getElementById('nav-menu-publications') :
    path.includes('/content/software/') ? [...document.querySelectorAll('#quarto-header a.nav-link')].find(a => new URL(a.href).pathname.endsWith('/content/software.html')) :
    path.includes('/content/recipes/') ? [...document.querySelectorAll('#quarto-header a.nav-link')].find(a => new URL(a.href).pathname.endsWith('/content/recipes.html')) : null;
  if (parent) {
    parent.classList.add('is-current-section');
    parent.setAttribute('aria-label', `${parent.textContent.trim()} (current section)`);
  }

  document.querySelectorAll('.presentation-preview').forEach(details => {
    details.addEventListener('toggle', () => {
      const frame = details.querySelector('iframe[data-pdf-src]');
      if (details.open && frame && !frame.hasAttribute('src')) frame.src = frame.dataset.pdfSrc;
    });
  });
  document.querySelectorAll('[data-video-id]').forEach(button => {
    const poster = button.querySelector('img');
    poster?.addEventListener('error', () => { poster.hidden = true; });
    if (poster?.complete && !poster.naturalWidth) poster.hidden = true;
    button.addEventListener('click', () => {
      const frame = document.createElement('iframe');
      frame.src = `https://www.youtube-nocookie.com/embed/${encodeURIComponent(button.dataset.videoId)}?autoplay=1`;
      frame.title = button.dataset.videoTitle;
      frame.allow = 'accelerometer; autoplay; encrypted-media; gyroscope; picture-in-picture';
      frame.allowFullscreen = true;
      frame.referrerPolicy = 'strict-origin-when-cross-origin';
      button.replaceWith(frame);
      frame.focus();
    });
  });
  document.querySelector('.print-recipe')?.addEventListener('click', () => window.print());
});

// One-time, progressive movement: content remains visible without JavaScript.
document.addEventListener('DOMContentLoaded', () => {
  if (!('IntersectionObserver' in window)) return;
  const selector = '.workshops-page #workshop-history';
  const observer = new IntersectionObserver(entries => entries.forEach(entry => {
    if (!entry.isIntersecting) return;
    entry.target.classList.add('editorial-reveal');
    observer.unobserve(entry.target);
  }), {threshold: .08});
  if (!matchMedia('(prefers-reduced-motion: reduce)').matches) document.querySelectorAll(selector).forEach(element => {
    if (element.getBoundingClientRect().top > innerHeight && !(location.hash && element.contains(document.getElementById(decodeURIComponent(location.hash.slice(1)))))) observer.observe(element);
  });

});

// Citation data stay in the existing APA reference list and BibTeX payloads.
document.addEventListener('click', async event => {
  const button = event.target.closest('button[data-action], .copy-btn');
  const card = button?.closest('.publication-entry');
  if (!card) return;
  const panel = card.querySelector('.toggle-area');
  const content = panel.querySelector('.content');
  if (button.classList.contains('copy-btn')) {
    const text = content.innerText;
    const status = panel.querySelector('.copy-toast');
    let copied = false;
    try { await navigator.clipboard.writeText(text); copied = true; } catch {
      const field = document.createElement('textarea');
      field.value = text; field.style.cssText = 'position:fixed;left:-9999px;';
      document.body.append(field); field.select();
      copied = document.execCommand('copy'); field.remove(); button.focus({preventScroll:true});
    }
    status.textContent = copied ? 'Copied' : 'Select the text to copy.';
    status.style.display = 'inline-block';
    setTimeout(() => { status.style.display = 'none'; }, 2200);
    return;
  }
  const mode = button.dataset.action;
  if (!['abstract','citation','bib'].includes(mode)) return;
  const closing = panel.dataset.current === mode && getComputedStyle(panel).display !== 'none';
  card.querySelectorAll('[data-action]').forEach(control => control.setAttribute('aria-expanded', String(control === button && !closing)));
  panel.style.display = closing ? 'none' : 'block';
  panel.dataset.current = closing ? '' : mode;
  if (closing) return;
  panel.querySelector('.panel-label').textContent = {abstract:'Abstract',citation:'Citation',bib:'BibTeX'}[mode];
  if (mode === 'citation') {
    const reference = document.getElementById(`ref-${card.dataset.key}`);
    content.innerHTML = reference?.innerHTML || 'Citation unavailable.';
    const owner = card.closest('[data-owner-name]')?.dataset.ownerName.replace(/\s+(Jr\.?|Sr\.?|II|III|IV)$/i,'').split(/\s+/);
    if (owner?.length) {
      const family = owner.at(-1).replace(/[.*+?^${}()|[\]\\]/g,'\\$&');
      const pattern = new RegExp(`\\b${family}(?:\\s+Jr\\.?)?,\\s*${owner[0][0]}\\.`, 'g');
      const walker = document.createTreeWalker(content, NodeFilter.SHOW_TEXT);
      const nodes=[];while(walker.nextNode())nodes.push(walker.currentNode);
      nodes.forEach(node => {
        if (!pattern.test(node.textContent)) return;
        pattern.lastIndex=0;
        const fragment=document.createDocumentFragment();let at=0;
        for (const match of node.textContent.matchAll(pattern)) {
          fragment.append(document.createTextNode(node.textContent.slice(at,match.index)));
          const strong=document.createElement('strong');strong.className='owner-name';strong.textContent=match[0];fragment.append(strong);at=match.index+match[0].length;
        }
        fragment.append(document.createTextNode(node.textContent.slice(at)));node.replaceWith(fragment);pattern.lastIndex=0;
      });
    }
  } else if (mode === 'bib') {
    const pre = document.createElement('pre');
    pre.textContent = card.querySelector('.payload-bibtex').textContent;
    content.replaceChildren(pre);
  } else content.textContent = card.querySelector('.payload-abstract').textContent;
});
