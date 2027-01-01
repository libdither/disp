<script lang="ts">
  /// Crisp inline SVG language emblem/logo badge for all languages on `/status`.
  interface Props {
    id: string
    size?: number
  }
  let { id, size = 16 }: Props = $props()

  // Short readable monogram & brand color for languages without a geometric icon
  const BADGES: Record<string, { bg: string; fg: string; text: string; shape?: 'hex' | 'round' | 'sq' }> = {
    c: { bg: '#3b72b5', fg: '#fff', text: 'C', shape: 'hex' },
    cpp: { bg: '#00599c', fg: '#fff', text: 'C++', shape: 'hex' },
    csharp: { bg: '#68217a', fg: '#fff', text: 'C#', shape: 'hex' },
    go: { bg: '#00add8', fg: '#fff', text: 'Go', shape: 'round' },
    javascript: { bg: '#f0db4f', fg: '#1e1e1e', text: 'JS', shape: 'sq' },
    typescript: { bg: '#3178c6', fg: '#fff', text: 'TS', shape: 'sq' },
    php: { bg: '#777bb4', fg: '#fff', text: 'php', shape: 'round' },
    fsharp: { bg: '#378bba', fg: '#fff', text: 'F#', shape: 'hex' },
    ocaml: { bg: '#ec6813', fg: '#fff', text: 'ML', shape: 'sq' },
    ada: { bg: '#023e8a', fg: '#fff', text: 'Ada', shape: 'hex' },
    odin: { bg: '#1d4ed8', fg: '#fff', text: 'Od', shape: 'hex' },
    fortran: { bg: '#734f96', fg: '#fff', text: 'F90', shape: 'sq' },
    gleam: { bg: '#ffaff3', fg: '#1e1b24', text: 'Gl', shape: 'round' },
    commonlisp: { bg: '#475569', fg: '#fff', text: 'CL', shape: 'round' },
    scheme: { bg: '#334155', fg: '#fff', text: 'λ', shape: 'round' },
    d: { bg: '#b03931', fg: '#fff', text: 'D', shape: 'round' },
    chapel: { bg: '#2563eb', fg: '#fff', text: 'Ch', shape: 'sq' },
    lisp: { bg: '#475569', fg: '#fff', text: 'λ)', shape: 'round' },
    perl: { bg: '#0298c3', fg: '#fff', text: 'Pl', shape: 'round' },
    erlang: { bg: '#a90533', fg: '#fff', text: 'e', shape: 'sq' },
    lean4: { bg: '#2563eb', fg: '#fff', text: 'L4', shape: 'hex' },
    dafny: { bg: '#0d9488', fg: '#fff', text: 'Df', shape: 'hex' },
    verus: { bg: '#0f766e', fg: '#fff', text: 'Vr', shape: 'hex' },
    blood: { bg: '#b91c1c', fg: '#fff', text: 'Bl', shape: 'round' },
    cakeml: { bg: '#9333ea', fg: '#fff', text: 'CM', shape: 'hex' },
    omega: { bg: '#4f46e5', fg: '#fff', text: 'Ω', shape: 'hex' },
    rattle: { bg: '#c2410c', fg: '#fff', text: 'Rt', shape: 'hex' },
    bend2: { bg: '#0891b2', fg: '#fff', text: 'B2', shape: 'hex' },
  }

  const badge = $derived(BADGES[id] ?? null)
</script>

<span class="lang-logo" style={`width:${size}px;height:${size}px`} aria-hidden="true">
  {#if id === 'disp-today' || id === 'disp-ideal'}
    <!-- Disp sprout mark -->
    <svg viewBox="0 0 20 20" width={size} height={size}>
      <rect width="20" height="20" rx="4" fill={id === 'disp-ideal' ? 'none' : '#10b981'} stroke="#10b981" stroke-width={id === 'disp-ideal' ? 1.8 : 0} />
      <path d="M10 15.5V9.5M10 9.5C10 6.5 6.8 5 5.2 6.2C4.2 7 5.5 9.8 10 9.5ZM10 9.5C10 6.5 13.2 5 14.8 6.2C15.8 7 14.5 9.8 10 9.5Z" fill={id === 'disp-ideal' ? '#10b981' : '#fff'} stroke={id === 'disp-ideal' ? '#10b981' : '#fff'} stroke-width="1.4" stroke-linecap="round" stroke-linejoin="round" />
    </svg>
  {:else if id === 'rust'}
    <!-- Rust cogwheel emblem -->
    <svg viewBox="0 0 20 20" width={size} height={size}>
      <circle cx="10" cy="10" r="8.2" fill="#ce422b" />
      <circle cx="10" cy="10" r="6" fill="none" stroke="#fff" stroke-width="1.6" stroke-dasharray="2.4 1.3" />
      <text x="10" y="13.2" text-anchor="middle" fill="#fff" font-size="9" font-weight="800" font-family="system-ui,sans-serif">R</text>
    </svg>
  {:else if id === 'python'}
    <!-- Python dual snake emblem -->
    <svg viewBox="0 0 20 20" width={size} height={size}>
      <path d="M9.8 2C6.4 2 6.7 3.5 6.7 3.5v1.9h3.2v.6H5.3S3 5.7 3 9.2s2 3.3 2 3.3h1.2v-1.7s-.1-2 2-2h3.3s1.9 0 1.9-1.8V3.9S13.7 2 9.8 2zm-1.6 1.2a.7.7 0 1 1 0 1.4.7.7 0 0 1 0-1.4z" fill="#3776ab" />
      <path d="M10.2 18c3.4 0 3.1-1.5 3.1-1.5v-1.9h-3.2V14h4.6s2.3.3 2.3-3.2-2-3.3-2-3.3h-1.2v1.7s.1 2-2 2H8.5s-1.9 0-1.9 1.8v3.1S6.3 18 10.2 18zm1.6-1.2a.7.7 0 1 1 0-1.4.7.7 0 0 1 0 1.4z" fill="#e5b822" />
    </svg>
  {:else if id === 'zig'}
    <!-- Zig lightning Z -->
    <svg viewBox="0 0 20 20" width={size} height={size}>
      <rect width="20" height="20" rx="3.5" fill="#f7a41d" />
      <path d="M4.2 5.5h11.6l-7.2 9h7.2" fill="none" stroke="#1e1b18" stroke-width="2.4" stroke-linecap="square" stroke-linejoin="miter" />
    </svg>
  {:else if id === 'nim'}
    <!-- Nim crown -->
    <svg viewBox="0 0 20 20" width={size} height={size}>
      <rect width="20" height="20" rx="4" fill="#2b2b2b" />
      <path d="M3.5 14L4.8 7l3.2 3L10 5.5 12 10l3.2-3 1.3 7z" fill="#f3d400" />
    </svg>
  {:else if id === 'ruby'}
    <!-- Ruby faceted gem -->
    <svg viewBox="0 0 20 20" width={size} height={size}>
      <polygon points="5,3.5 15,3.5 18,7.5 10,17 2,7.5" fill="#cc342d" />
      <polygon points="5,3.5 15,3.5 13,7.5 7,7.5" fill="#e86a64" />
      <polygon points="7,7.5 13,7.5 10,17" fill="#a8231d" />
    </svg>
  {:else if id === 'julia'}
    <!-- Julia 3-dot triad -->
    <svg viewBox="0 0 20 20" width={size} height={size}>
      <circle cx="10" cy="5.8" r="3.6" fill="#389826" />
      <circle cx="5.8" cy="13.5" r="3.6" fill="#cb3c33" />
      <circle cx="14.2" cy="13.5" r="3.6" fill="#9558b2" />
    </svg>
  {:else if id === 'haskell'}
    <!-- Haskell >>= chevron -->
    <svg viewBox="0 0 20 20" width={size} height={size}>
      <rect width="20" height="20" rx="3.5" fill="#5e5086" />
      <path d="M3.5 5.5l3.5 4.5-3.5 4.5M7.5 5.5L11 10l-3.5 4.5M11 10l3.5 4.5" fill="none" stroke="#fff" stroke-width="1.9" stroke-linecap="round" stroke-linejoin="round" />
      <path d="M12.5 8.2h4M13.6 11h2.9" stroke="#d8ccf2" stroke-width="1.6" stroke-linecap="round" />
    </svg>
  {:else if id === 'java'}
    <!-- Java cup + steam -->
    <svg viewBox="0 0 20 20" width={size} height={size}>
      <rect width="20" height="20" rx="4" fill="#e76f00" />
      <path d="M5.5 9.5h7v3.8a3.2 3.2 0 0 1-3.2 3.2h-.6a3.2 3.2 0 0 1-3.2-3.2V9.5zm7 1h1.5a1.5 1.5 0 0 1 0 3H12.5" fill="none" stroke="#fff" stroke-width="1.6" stroke-linejoin="round" />
      <path d="M7.8 6.8c0-1 .8-1.4.8-2.3M10.4 6.8c0-1 .8-1.4.8-2.3" fill="none" stroke="#fff" stroke-width="1.4" stroke-linecap="round" />
    </svg>
  {:else if id === 'kotlin'}
    <!-- Kotlin banner -->
    <svg viewBox="0 0 20 20" width={size} height={size}>
      <polygon points="3,3 17,3 10,10 17,17 3,17" fill="#7f52ff" />
      <polygon points="3,3 17,3 3,17" fill="#e44857" opacity="0.85" />
    </svg>
  {:else if id === 'swift'}
    <!-- Swift bird wing -->
    <svg viewBox="0 0 20 20" width={size} height={size}>
      <rect width="20" height="20" rx="4" fill="#f05138" />
      <path d="M5 13.5c3.5 1.8 7.6 1.2 10.5-1.2-1.8-.3-3.4-1.4-4.7-2.9 1.6.7 3.2.8 4.4.3-1.4-2.5-3.4-4.5-6.2-5.4 1.6 1.8 2.4 3.5 2.4 4.8-2.2-1.2-4.2-2.7-5.8-4.5 1.2 2.4 2.8 4.4 4.8 5.8-2 .4-3.7 0-5.4-.9 1.1 1.6 2.7 3.1 4.5 3.8" fill="#fff" />
    </svg>
  {:else if id === 'dart'}
    <!-- Dart folded arrow -->
    <svg viewBox="0 0 20 20" width={size} height={size}>
      <polygon points="4,10 10,4 16.5,10.5 16.5,16.5 10.5,16.5" fill="#0175c2" />
      <polygon points="4,10 10,4 13,7 7,13" fill="#40c4ff" />
    </svg>
  {:else if id === 'crystal'}
    <!-- Crystal octahedron -->
    <svg viewBox="0 0 20 20" width={size} height={size}>
      <polygon points="10,2 17,6 17,14 10,18 3,14 3,6" fill="#334155" />
      <polygon points="10,2 17,6 10,10 3,6" fill="#64748b" />
      <polygon points="10,10 17,14 10,18" fill="#1e293b" />
    </svg>
  {:else if id === 'elixir'}
    <!-- Elixir droplet -->
    <svg viewBox="0 0 20 20" width={size} height={size}>
      <path d="M10 2.2C10 2.2 4.5 8.5 4.5 12.6a5.5 5.5 0 0 0 11 0C15.5 8.5 10 2.2 10 2.2z" fill="#6e4a7e" />
      <path d="M10 4.8c-1.8 2.4-3.2 5-3.2 7.4a3.2 3.2 0 0 0 3.2 3.2" fill="none" stroke="#c8a8dc" stroke-width="1.3" stroke-linecap="round" />
    </svg>
  {:else if id === 'lua'}
    <!-- Lua moon + satellite -->
    <svg viewBox="0 0 20 20" width={size} height={size}>
      <circle cx="9.2" cy="10.8" r="6.8" fill="#1c2a78" />
      <circle cx="11.8" cy="8.2" r="2" fill="#fff" />
      <circle cx="15.8" cy="4.2" r="1.9" fill="#1c2a78" />
    </svg>
  {:else if id === 'racket'}
    <!-- Racket lambda circle -->
    <svg viewBox="0 0 20 20" width={size} height={size}>
      <circle cx="10" cy="10" r="8.2" fill="#3e5ba9" />
      <path d="M10 1.8A8.2 8.2 0 0 0 2.5 13.4L10 10V1.8z" fill="#9f1d20" />
      <path d="M7 15.2l3-6.2 3 6.2M8.2 5.4l1.8 3.6" fill="none" stroke="#fff" stroke-width="1.9" stroke-linecap="round" stroke-linejoin="round" />
    </svg>
  {:else if id === 'blood'}
    <!-- Blood crimson droplet + generational ring -->
    <svg viewBox="0 0 20 20" width={size} height={size}>
      <path d="M10 2.2C10 2.2 4.4 8.6 4.4 12.6a5.6 5.6 0 0 0 11.2 0C15.6 8.6 10 2.2 10 2.2z" fill="#b91c1c" />
      <circle cx="10" cy="12.5" r="2.6" fill="none" stroke="#fecaca" stroke-width="1.35" />
    </svg>
  {:else if id === 'verus'}
    <!-- Verus verified shield -->
    <svg viewBox="0 0 20 20" width={size} height={size}>
      <path d="M10 2L17 4.8V10.2C17 14.3 14 17.2 10 18.4C6 17.2 3 14.3 3 10.2V4.8L10 2Z" fill="#0f766e" />
      <path d="M6.8 10.1L9.1 12.4L13.5 7.7" fill="none" stroke="#fff" stroke-width="1.9" stroke-linecap="round" stroke-linejoin="round" />
    </svg>
  {:else if id === 'cakeml'}
    <!-- CakeML stacked mechanized layers -->
    <svg viewBox="0 0 20 20" width={size} height={size}>
      <rect width="20" height="20" rx="4" fill="#9333ea" />
      <rect x="4" y="12.6" width="12" height="3.2" rx="1" fill="#fff" />
      <rect x="5.4" y="8.4" width="9.2" height="3" rx="1" fill="#e9d5ff" />
      <rect x="7" y="4.5" width="6" height="2.7" rx="1" fill="#fff" />
    </svg>
  {:else if id === 'omega'}
    <!-- Omega sMLTT linear emblem -->
    <svg viewBox="0 0 20 20" width={size} height={size}>
      <polygon points="10,1.4 17.6,5.7 17.6,14.3 10,18.6 2.4,14.3 2.4,5.7" fill="#4f46e5" />
      <path d="M5.6 14h2.8v-1.2a4.1 4.1 0 1 1 3.2 0V14h2.8" fill="none" stroke="#fff" stroke-width="1.8" stroke-linecap="round" stroke-linejoin="round" />
    </svg>
  {:else if id === 'rattle'}
    <!-- Rattle AnTT proved Rust gear-diamond -->
    <svg viewBox="0 0 20 20" width={size} height={size}>
      <polygon points="10,1.6 18.2,10 10,18.4 1.8,10" fill="#c2410c" />
      <polygon points="10,5.2 14.6,10 10,14.8 5.4,10" fill="none" stroke="#ffedd5" stroke-width="1.5" />
      <circle cx="10" cy="10" r="1.7" fill="#fff" />
    </svg>
  {:else if id === 'bend2'}
    <!-- Bend 2 dependent interaction-curve mark -->
    <svg viewBox="0 0 20 20" width={size} height={size}>
      <rect width="20" height="20" rx="4.5" fill="#0891b2" />
      <path d="M5.5 14.5C5.5 8.5 14.5 11.5 14.5 5.5" fill="none" stroke="#fff" stroke-width="2.2" stroke-linecap="round" />
      <circle cx="5.5" cy="14.5" r="2" fill="#cffafe" />
      <circle cx="14.5" cy="5.5" r="2" fill="#cffafe" />
    </svg>
  {:else if badge}
    <svg viewBox="0 0 20 20" width={size} height={size}>
      {#if badge.shape === 'hex'}
        <polygon points="10,1.4 17.6,5.7 17.6,14.3 10,18.6 2.4,14.3 2.4,5.7" fill={badge.bg} />
      {:else if badge.shape === 'round'}
        <circle cx="10" cy="10" r="8.6" fill={badge.bg} />
      {:else}
        <rect x="1.6" y="1.6" width="16.8" height="16.8" rx="3.2" fill={badge.bg} />
      {/if}
      <text
        x="10"
        y={badge.text.length >= 3 ? '12.6' : '13.2'}
        text-anchor="middle"
        fill={badge.fg}
        font-size={badge.text.length >= 3 ? '6.6' : badge.text.length === 2 ? '8.4' : '10.4'}
        font-weight="800"
        font-family="system-ui,-apple-system,sans-serif"
      >{badge.text}</text>
    </svg>
  {:else}
    <svg viewBox="0 0 20 20" width={size} height={size}>
      <rect x="2" y="2" width="16" height="16" rx="4" fill="#64748b" />
      <text x="10" y="13.2" text-anchor="middle" fill="#fff" font-size="9" font-weight="700" font-family="system-ui,sans-serif">
        {id.slice(0, 2).toUpperCase()}
      </text>
    </svg>
  {/if}
</span>

<style>
  .lang-logo {
    display: inline-flex;
    align-items: center;
    justify-content: center;
    flex-shrink: 0;
    vertical-align: middle;
    line-height: 0;
  }
  .lang-logo svg {
    display: block;
  }
</style>
