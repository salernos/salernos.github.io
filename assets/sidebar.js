document.addEventListener('DOMContentLoaded', () => {
  const sidebar = document.getElementById('site-sidebar');
  const mobileHeader = document.querySelector('.mobile-site-header');
  const backdrop = document.querySelector('.sidebar-backdrop');
  const toggle = document.querySelector('.sidebar-toggle');
  const mobileToggle = document.querySelector('.mobile-menu-toggle');
  if (!sidebar || !mobileHeader || !toggle || !mobileToggle || !backdrop) return;
  const header = document.getElementById('quarto-header');
  document.body.insertBefore(sidebar, header);
  document.body.insertBefore(mobileHeader, header);
  document.body.insertBefore(backdrop, header);
  const search = document.getElementById('quarto-search');
  if (search) document.getElementById('sidebar-search').append(search);
  const mobile = matchMedia('(max-width: 767px)');
  let preference = null;
  try { preference = localStorage.getItem('salerno-sidebar'); } catch (_) {}
  let collapsed = preference ? preference === 'collapsed' : matchMedia('(max-width: 1280px)').matches;
  const update = () => {
    document.documentElement.style.setProperty('--nav-height', mobile.matches ? '60px' : '0px');
    document.body.classList.toggle('sidebar-collapsed', !mobile.matches && collapsed);
    toggle.setAttribute('aria-expanded', String(!collapsed));
    toggle.setAttribute('aria-label', collapsed ? 'Expand sidebar' : 'Collapse sidebar');
    toggle.title = collapsed ? 'Expand sidebar' : 'Collapse sidebar';
    if (!mobile.matches) {
      document.body.classList.remove('sidebar-open');
      mobileToggle.setAttribute('aria-expanded', 'false');
    }
    sidebar.inert = mobile.matches && !document.body.classList.contains('sidebar-open');
  };
  toggle.addEventListener('click', () => {
    if (mobile.matches) { closeMobile(); return; }
    collapsed = !collapsed;
    try { localStorage.setItem('salerno-sidebar', collapsed ? 'collapsed' : 'expanded'); } catch (_) {}
    update();
  });
  function closeMobile() {
    document.body.classList.remove('sidebar-open');
    mobileToggle.setAttribute('aria-expanded', 'false');
    mobileToggle.setAttribute('aria-label', 'Open navigation');
    sidebar.inert = true;
    mobileToggle.focus();
  }
  mobileToggle.addEventListener('click', () => {
    const open = !document.body.classList.contains('sidebar-open');
    document.body.classList.toggle('sidebar-open', open);
    sidebar.inert = !open;
    mobileToggle.setAttribute('aria-expanded', String(open));
    mobileToggle.setAttribute('aria-label', open ? 'Close navigation' : 'Open navigation');
    if (open) toggle.focus();
  });
  backdrop.addEventListener('click', closeMobile);
  document.addEventListener('keydown', event => { if (event.key === 'Escape' && document.body.classList.contains('sidebar-open')) closeMobile(); });
  mobile.addEventListener('change', update);
  const path = location.pathname.replace(/\/index\.html$/, '/');
  let active = path === '/' ? 'home' : path.includes('/research/publications') ? 'publications' : path.includes('/research/conference') ? 'conference' : path.includes('/research/editorials') ? 'editorials' : path.includes('/software') ? 'software' : path.includes('/presentations/workshops') ? 'teaching' : path.includes('/presentations/talks') ? 'talks' : path.includes('/presentations/posters') ? 'posters' : path.includes('/recipes') ? 'recipes' : path.includes('/cv') ? 'cv' : path.includes('/good') || path.includes('/service-and-community') ? 'service' : path.includes('/research') ? 'research' : '';
  const current = sidebar.querySelector(`[data-nav="${active}"]`);
  if (current) {
    current.setAttribute('aria-current', 'page');
    const group = current.closest('details');
    if (group) { group.classList.add('is-current'); group.open = !collapsed; }
  }
  sidebar.querySelectorAll('.sidebar-nav a').forEach(a => { a.title = a.textContent.trim(); });
  sidebar.querySelectorAll('.nav-group summary').forEach(a => { a.title = a.textContent.trim(); });
  sidebar.querySelectorAll('.nav-group').forEach(group => {
    group.addEventListener('toggle', () => {
      if (!group.open || !collapsed || mobile.matches) return;
      const top = group.querySelector('summary').getBoundingClientRect().top;
      const height = group.querySelector('.nav-submenu').offsetHeight;
      group.style.setProperty('--submenu-top', `${Math.min(top, Math.max(8, innerHeight - height - 8))}px`);
      sidebar.querySelectorAll('.nav-group').forEach(other => { if (other !== group) other.open = false; });
    });
  });
  document.body.classList.add('sidebar-ready');
  update();
});
