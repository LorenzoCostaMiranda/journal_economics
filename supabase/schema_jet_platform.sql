-- ==============================================================================
-- JORNAL ECONÔMICO DO TOCANTINS (JET) — SCHEMA SUPABASE POSTGRESQL
-- Plataforma de Leitores (Newsletter Opcional), Telemetria & Painel Analytics
--
-- Como instalar (execução única e idempotente):
--   1. Acesse o projeto no painel da Supabase -> SQL Editor -> New Query
--   2. Cole todo este arquivo e clique em "Run"
--   3. Defina o Token Privado da Equipe substituindo 'SEU_TOKEN_SECRETO_AQUI'
--      no comando UPDATE admin_settings ao final (ou usando o Guia em
--      scripts/newsletter/GUIA_CONFIGURACAO_SUPABASE_BREVO.md).
-- ==============================================================================

CREATE EXTENSION IF NOT EXISTS pgcrypto;

-- ------------------------------------------------------------------------------
-- 1. TABELAS PRINCIPAIS (PRIVADAS — BLOQUEADAS VIA RLS PARA ANON)
-- ------------------------------------------------------------------------------

CREATE TABLE IF NOT EXISTS public.subscribers (
  id uuid PRIMARY KEY DEFAULT gen_random_uuid(),
  email text NOT NULL UNIQUE,
  name text NOT NULL DEFAULT '',
  status text NOT NULL DEFAULT 'active' CHECK (status IN ('active', 'unsubscribed')),
  pref_feed boolean NOT NULL DEFAULT true,
  pref_boletins_free boolean NOT NULL DEFAULT true,
  plan_tier text NOT NULL DEFAULT 'free' CHECK (plan_tier IN ('free', 'paid')),
  manage_token uuid NOT NULL UNIQUE DEFAULT gen_random_uuid(),
  source_page text NOT NULL DEFAULT 'portal',
  welcome_sent_at timestamptz NULL,
  created_at timestamptz NOT NULL DEFAULT now(),
  updated_at timestamptz NOT NULL DEFAULT now(),
  unsubscribed_at timestamptz NULL
);

CREATE INDEX IF NOT EXISTS idx_subscribers_status ON public.subscribers (status);
CREATE INDEX IF NOT EXISTS idx_subscribers_created_at ON public.subscribers (created_at DESC);
CREATE INDEX IF NOT EXISTS idx_subscribers_welcome ON public.subscribers (status, welcome_sent_at);

CREATE TABLE IF NOT EXISTS public.page_events (
  id uuid PRIMARY KEY DEFAULT gen_random_uuid(),
  occurred_at timestamptz NOT NULL DEFAULT now(),
  visitor_id text NOT NULL,
  session_id text NOT NULL,
  page_key text NOT NULL,
  section_key text NOT NULL DEFAULT '',
  post_id text NOT NULL DEFAULT '',
  post_title text NOT NULL DEFAULT '',
  device_type text NOT NULL DEFAULT 'desktop' CHECK (device_type IN ('desktop', 'mobile', 'tablet')),
  viewport_w integer NOT NULL DEFAULT 0,
  referrer_host text NOT NULL DEFAULT 'direto',
  utm_source text NOT NULL DEFAULT '',
  active_seconds integer NOT NULL DEFAULT 0 CHECK (active_seconds >= 0 AND active_seconds <= 1800),
  is_returning boolean NOT NULL DEFAULT false
);

CREATE INDEX IF NOT EXISTS idx_page_events_occurred ON public.page_events (occurred_at DESC);
CREATE INDEX IF NOT EXISTS idx_page_events_page ON public.page_events (page_key, occurred_at DESC);
CREATE INDEX IF NOT EXISTS idx_page_events_post ON public.page_events (post_id) WHERE post_id <> '';
CREATE INDEX IF NOT EXISTS idx_page_events_session ON public.page_events (session_id);

CREATE TABLE IF NOT EXISTS public.download_events (
  id uuid PRIMARY KEY DEFAULT gen_random_uuid(),
  occurred_at timestamptz NOT NULL DEFAULT now(),
  visitor_id text NOT NULL,
  session_id text NOT NULL,
  file_name text NOT NULL,
  file_path text NOT NULL,
  file_ext text NOT NULL DEFAULT '',
  category text NOT NULL DEFAULT 'Outro',
  action_type text NOT NULL DEFAULT 'download' CHECK (action_type IN ('download', 'view_pdf')),
  page_key text NOT NULL DEFAULT 'portal',
  device_type text NOT NULL DEFAULT 'desktop' CHECK (device_type IN ('desktop', 'mobile', 'tablet'))
);

CREATE INDEX IF NOT EXISTS idx_download_events_occurred ON public.download_events (occurred_at DESC);
CREATE INDEX IF NOT EXISTS idx_download_events_file ON public.download_events (file_name, category);

CREATE TABLE IF NOT EXISTS public.email_dispatches (
  id uuid PRIMARY KEY DEFAULT gen_random_uuid(),
  content_type text NOT NULL CHECK (content_type IN ('feed', 'boletim_flash', 'boletim_zoom', 'welcome')),
  content_key text NOT NULL UNIQUE,
  subject text NOT NULL,
  recipients_count integer NOT NULL DEFAULT 0,
  sent_ok integer NOT NULL DEFAULT 0,
  sent_fail integer NOT NULL DEFAULT 0,
  details_json jsonb NOT NULL DEFAULT '{}'::jsonb,
  sent_at timestamptz NOT NULL DEFAULT now()
);

CREATE INDEX IF NOT EXISTS idx_email_dispatches_sent_at ON public.email_dispatches (sent_at DESC);

CREATE TABLE IF NOT EXISTS public.admin_settings (
  key text PRIMARY KEY,
  value_text text NOT NULL,
  updated_at timestamptz NOT NULL DEFAULT now()
);

-- Ativa Row Level Security (RLS) em TODAS as tabelas.
-- Sem nenhuma policy para anon/authenticated, leituras diretas via REST ficam 100% bloqueadas.
ALTER TABLE public.subscribers ENABLE ROW LEVEL SECURITY;
ALTER TABLE public.page_events ENABLE ROW LEVEL SECURITY;
ALTER TABLE public.download_events ENABLE ROW LEVEL SECURITY;
ALTER TABLE public.email_dispatches ENABLE ROW LEVEL SECURITY;
ALTER TABLE public.admin_settings ENABLE ROW LEVEL SECURITY;

REVOKE ALL ON public.subscribers FROM anon, authenticated;
REVOKE ALL ON public.page_events FROM anon, authenticated;
REVOKE ALL ON public.download_events FROM anon, authenticated;
REVOKE ALL ON public.email_dispatches FROM anon, authenticated;
REVOKE ALL ON public.admin_settings FROM anon, authenticated;

-- ------------------------------------------------------------------------------
-- 2. FUNÇÕES AUXILIARES INTERNAS (PRIVADAS)
-- ------------------------------------------------------------------------------

CREATE OR REPLACE FUNCTION public._jet_is_valid_admin_token(p_token text)
RETURNS boolean
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path = public, extensions
AS $$
DECLARE
  v_stored_hash text;
  v_input_hash text;
BEGIN
  IF p_token IS NULL OR length(trim(p_token)) < 8 THEN
    RETURN false;
  END IF;

  SELECT value_text INTO v_stored_hash
  FROM public.admin_settings
  WHERE key = 'analytics_token_sha256';

  IF v_stored_hash IS NULL OR length(trim(v_stored_hash)) = 0 THEN
    RETURN false;
  END IF;

  v_input_hash := encode(extensions.digest(convert_to(trim(p_token), 'UTF8'), 'sha256'), 'hex');
  RETURN lower(v_input_hash) = lower(trim(v_stored_hash));
END;
$$;

REVOKE ALL ON FUNCTION public._jet_is_valid_admin_token(text) FROM PUBLIC, anon, authenticated;

-- ------------------------------------------------------------------------------
-- 3. RPCs PÚBLICAS (ESCRITA SEGURA PARA O PORTAL & AUTOGESTÃO DO LEITOR)
-- ------------------------------------------------------------------------------

-- 3.1 Cadastro / Atualização opcional do leitor (sem senha)
CREATE OR REPLACE FUNCTION public.rpc_subscribe_reader(
  p_email text,
  p_name text DEFAULT '',
  p_pref_feed boolean DEFAULT true,
  p_pref_boletins_free boolean DEFAULT true,
  p_source_page text DEFAULT 'portal'
)
RETURNS jsonb
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path = public, extensions
AS $$
DECLARE
  v_email text;
  v_name text;
  v_exists boolean := false;
  v_row public.subscribers%ROWTYPE;
BEGIN
  v_email := lower(trim(coalesce(p_email, '')));
  IF v_email !~ '^[a-z0-9._%+\-]+@[a-z0-9.\-]+\.[a-z]{2,}$' THEN
    RETURN jsonb_build_object('ok', false, 'error', 'Informe um endereço de e-mail válido.');
  END IF;

  v_name := left(trim(coalesce(p_name, '')), 120);

  SELECT EXISTS(SELECT 1 FROM public.subscribers WHERE email = v_email) INTO v_exists;

  INSERT INTO public.subscribers (
    email, name, status, pref_feed, pref_boletins_free, source_page, updated_at, unsubscribed_at
  )
  VALUES (
    v_email,
    v_name,
    'active',
    coalesce(p_pref_feed, true),
    coalesce(p_pref_boletins_free, true),
    left(trim(coalesce(p_source_page, 'portal')), 64),
    now(),
    NULL
  )
  ON CONFLICT (email) DO UPDATE SET
    name = CASE WHEN length(EXCLUDED.name) > 0 THEN EXCLUDED.name ELSE public.subscribers.name END,
    status = 'active',
    pref_feed = EXCLUDED.pref_feed,
    pref_boletins_free = EXCLUDED.pref_boletins_free,
    updated_at = now(),
    unsubscribed_at = NULL
  RETURNING * INTO v_row;

  RETURN jsonb_build_object(
    'ok', true,
    'already_existed', v_exists,
    'email', v_row.email,
    'name', v_row.name,
    'status', v_row.status,
    'pref_feed', v_row.pref_feed,
    'pref_boletins_free', v_row.pref_boletins_free,
    'manage_token', v_row.manage_token
  );
END;
$$;

-- 3.2 Leitura das preferências via manage_token único (usado em preferencias.html)
CREATE OR REPLACE FUNCTION public.rpc_get_subscription(p_manage_token uuid)
RETURNS jsonb
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path = public
AS $$
DECLARE
  v_row public.subscribers%ROWTYPE;
  v_masked text;
  v_parts text[];
BEGIN
  IF p_manage_token IS NULL THEN
    RETURN jsonb_build_object('ok', false, 'error', 'Token de assinatura inválido.');
  END IF;

  SELECT * INTO v_row FROM public.subscribers WHERE manage_token = p_manage_token;
  IF NOT FOUND THEN
    RETURN jsonb_build_object('ok', false, 'error', 'Assinatura não encontrada.');
  END IF;

  v_parts := string_to_array(v_row.email, '@');
  v_masked := left(v_parts[1], 2) || '***@' || coalesce(v_parts[2], '');

  RETURN jsonb_build_object(
    'ok', true,
    'email_masked', v_masked,
    'name', v_row.name,
    'status', v_row.status,
    'pref_feed', v_row.pref_feed,
    'pref_boletins_free', v_row.pref_boletins_free,
    'created_at', v_row.created_at
  );
END;
$$;

-- 3.3 Atualização ou cancelamento LGPD via manage_token único
CREATE OR REPLACE FUNCTION public.rpc_update_subscription(
  p_manage_token uuid,
  p_pref_feed boolean,
  p_pref_boletins_free boolean,
  p_status text DEFAULT 'active'
)
RETURNS jsonb
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path = public
AS $$
DECLARE
  v_status text;
  v_row public.subscribers%ROWTYPE;
BEGIN
  IF p_manage_token IS NULL THEN
    RETURN jsonb_build_object('ok', false, 'error', 'Token inválido.');
  END IF;

  v_status := CASE WHEN p_status = 'unsubscribed' THEN 'unsubscribed' ELSE 'active' END;

  UPDATE public.subscribers
  SET
    pref_feed = coalesce(p_pref_feed, pref_feed),
    pref_boletins_free = coalesce(p_pref_boletins_free, pref_boletins_free),
    status = v_status,
    updated_at = now(),
    unsubscribed_at = CASE WHEN v_status = 'unsubscribed' THEN now() ELSE NULL END
  WHERE manage_token = p_manage_token
  RETURNING * INTO v_row;

  IF NOT FOUND THEN
    RETURN jsonb_build_object('ok', false, 'error', 'Assinatura não encontrada.');
  END IF;

  RETURN jsonb_build_object(
    'ok', true,
    'status', v_row.status,
    'pref_feed', v_row.pref_feed,
    'pref_boletins_free', v_row.pref_boletins_free
  );
END;
$$;

-- 3.4 Telemetria: registrar visualização de página/aba/matéria
CREATE OR REPLACE FUNCTION public.rpc_track_page(
  p_session_id text,
  p_visitor_id text,
  p_page_key text,
  p_section_key text DEFAULT '',
  p_post_id text DEFAULT '',
  p_post_title text DEFAULT '',
  p_device_type text DEFAULT 'desktop',
  p_viewport_w integer DEFAULT 0,
  p_referrer_host text DEFAULT 'direto',
  p_utm_source text DEFAULT '',
  p_is_returning boolean DEFAULT false
)
RETURNS jsonb
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path = public
AS $$
DECLARE
  v_id uuid;
  v_dev text;
BEGIN
  IF length(trim(coalesce(p_session_id, ''))) < 6 OR length(trim(coalesce(p_visitor_id, ''))) < 6 THEN
    RETURN jsonb_build_object('ok', false);
  END IF;

  v_dev := CASE
    WHEN p_device_type IN ('desktop', 'mobile', 'tablet') THEN p_device_type
    ELSE 'desktop'
  END;

  INSERT INTO public.page_events (
    visitor_id, session_id, page_key, section_key, post_id, post_title,
    device_type, viewport_w, referrer_host, utm_source, is_returning
  )
  VALUES (
    left(trim(p_visitor_id), 80),
    left(trim(p_session_id), 80),
    left(trim(coalesce(p_page_key, 'index')), 40),
    left(trim(coalesce(p_section_key, '')), 80),
    left(trim(coalesce(p_post_id, '')), 120),
    left(trim(coalesce(p_post_title, '')), 240),
    v_dev,
    greatest(0, least(10000, coalesce(p_viewport_w, 0))),
    left(lower(trim(coalesce(p_referrer_host, 'direto'))), 120),
    left(lower(trim(coalesce(p_utm_source, ''))), 80),
    coalesce(p_is_returning, false)
  )
  RETURNING id INTO v_id;

  RETURN jsonb_build_object('ok', true, 'event_id', v_id);
END;
$$;

-- 3.5 Telemetria: atualizar tempo ativo real (em segundos) da visualização
CREATE OR REPLACE FUNCTION public.rpc_update_engagement(
  p_event_id uuid,
  p_session_id text,
  p_active_seconds integer
)
RETURNS jsonb
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path = public
AS $$
DECLARE
  v_sec integer;
BEGIN
  IF p_event_id IS NULL OR length(trim(coalesce(p_session_id, ''))) < 6 THEN
    RETURN jsonb_build_object('ok', false);
  END IF;

  v_sec := greatest(0, least(1800, coalesce(p_active_seconds, 0)));

  UPDATE public.page_events
  SET active_seconds = greatest(active_seconds, v_sec)
  WHERE id = p_event_id
    AND session_id = left(trim(p_session_id), 80);

  RETURN jsonb_build_object('ok', FOUND);
END;
$$;

-- 3.6 Telemetria: registrar downloads / aberturas de arquivos (PDF, XLSX, RDS, CSV)
CREATE OR REPLACE FUNCTION public.rpc_track_download(
  p_session_id text,
  p_visitor_id text,
  p_file_name text,
  p_file_path text,
  p_file_ext text DEFAULT '',
  p_category text DEFAULT 'Outro',
  p_action_type text DEFAULT 'download',
  p_page_key text DEFAULT 'portal',
  p_device_type text DEFAULT 'desktop'
)
RETURNS jsonb
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path = public
AS $$
DECLARE
  v_act text;
  v_dev text;
BEGIN
  IF length(trim(coalesce(p_file_name, ''))) = 0 THEN
    RETURN jsonb_build_object('ok', false);
  END IF;

  v_act := CASE WHEN p_action_type = 'view_pdf' THEN 'view_pdf' ELSE 'download' END;
  v_dev := CASE WHEN p_device_type IN ('desktop', 'mobile', 'tablet') THEN p_device_type ELSE 'desktop' END;

  INSERT INTO public.download_events (
    visitor_id, session_id, file_name, file_path, file_ext, category, action_type, page_key, device_type
  )
  VALUES (
    left(trim(coalesce(p_visitor_id, 'anon')), 80),
    left(trim(coalesce(p_session_id, 'sess')), 80),
    left(trim(p_file_name), 200),
    left(trim(coalesce(p_file_path, p_file_name)), 400),
    left(lower(trim(coalesce(p_file_ext, ''))), 16),
    left(trim(coalesce(p_category, 'Outro')), 60),
    v_act,
    left(trim(coalesce(p_page_key, 'portal')), 40),
    v_dev
  );

  RETURN jsonb_build_object('ok', true);
END;
$$;

GRANT EXECUTE ON FUNCTION public.rpc_subscribe_reader(text, text, boolean, boolean, text) TO anon, authenticated;
GRANT EXECUTE ON FUNCTION public.rpc_get_subscription(uuid) TO anon, authenticated;
GRANT EXECUTE ON FUNCTION public.rpc_update_subscription(uuid, boolean, boolean, text) TO anon, authenticated;
GRANT EXECUTE ON FUNCTION public.rpc_track_page(text, text, text, text, text, text, text, integer, text, text, boolean) TO anon, authenticated;
GRANT EXECUTE ON FUNCTION public.rpc_update_engagement(uuid, text, integer) TO anon, authenticated;
GRANT EXECUTE ON FUNCTION public.rpc_track_download(text, text, text, text, text, text, text, text, text) TO anon, authenticated;

-- ------------------------------------------------------------------------------
-- 4. RPCs PRIVADAS DO PAINEL DE AUDIÊNCIA (/analytics/) — EXIGEM TOKEN VÁLIDO
-- ------------------------------------------------------------------------------

CREATE OR REPLACE FUNCTION public.rpc_admin_verify_token(p_admin_token text)
RETURNS jsonb
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path = public
AS $$
BEGIN
  RETURN jsonb_build_object('ok', public._jet_is_valid_admin_token(p_admin_token));
END;
$$;

CREATE OR REPLACE FUNCTION public.rpc_admin_dashboard(
  p_admin_token text,
  p_granularity text DEFAULT 'day',
  p_days_back integer DEFAULT 30
)
RETURNS jsonb
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path = public
AS $$
DECLARE
  v_gran text;
  v_days integer;
  v_start timestamptz;
  v_prev_start timestamptz;
  v_tz text := 'America/Sao_Paulo';

  v_pv bigint := 0;
  v_prev_pv bigint := 0;
  v_uv bigint := 0;
  v_prev_uv bigint := 0;
  v_returning_uv bigint := 0;
  v_avg_session_sec numeric := 0;
  v_prev_avg_session_sec numeric := 0;
  v_avg_page_sec numeric := 0;
  v_dl_total bigint := 0;
  v_prev_dl_total bigint := 0;

  v_sub_active bigint := 0;
  v_sub_new bigint := 0;
  v_sub_unsub bigint := 0;
  v_sub_feed bigint := 0;
  v_sub_boletins bigint := 0;

  v_series jsonb;
  v_sub_series jsonb;
  v_downloads jsonb;
  v_dl_categories jsonb;
  v_pages jsonb;
  v_posts jsonb;
  v_devices jsonb;
  v_referrers jsonb;
  v_dispatches jsonb;
BEGIN
  IF NOT public._jet_is_valid_admin_token(p_admin_token) THEN
    RETURN jsonb_build_object('ok', false, 'error', 'Token administrativo inválido ou não configurado.');
  END IF;

  v_gran := CASE
    WHEN p_granularity IN ('day', 'month', 'semester', 'year') THEN p_granularity
    ELSE 'day'
  END;

  v_days := greatest(7, least(3650, coalesce(p_days_back,
    CASE v_gran
      WHEN 'day' THEN 30
      WHEN 'month' THEN 365
      WHEN 'semester' THEN 1095
      ELSE 1825
    END
  )));

  v_start := now() - (v_days || ' days')::interval;
  v_prev_start := v_start - (v_days || ' days')::interval;

  -- KPIs de Tráfego (atual e anterior)
  SELECT
    count(*),
    count(DISTINCT visitor_id),
    count(DISTINCT CASE WHEN is_returning THEN visitor_id END),
    coalesce(round(avg(NULLIF(active_seconds, 0))), 0)
  INTO v_pv, v_uv, v_returning_uv, v_avg_page_sec
  FROM public.page_events
  WHERE occurred_at >= v_start;

  SELECT count(*), count(DISTINCT visitor_id)
  INTO v_prev_pv, v_prev_uv
  FROM public.page_events
  WHERE occurred_at >= v_prev_start AND occurred_at < v_start;

  -- Tempo médio por sessão/usuário no período atual e anterior
  SELECT coalesce(round(avg(sess_sec)), 0)
  INTO v_avg_session_sec
  FROM (
    SELECT session_id, sum(active_seconds) AS sess_sec
    FROM public.page_events
    WHERE occurred_at >= v_start
    GROUP BY session_id
    HAVING sum(active_seconds) > 0
  ) s;

  SELECT coalesce(round(avg(sess_sec)), 0)
  INTO v_prev_avg_session_sec
  FROM (
    SELECT session_id, sum(active_seconds) AS sess_sec
    FROM public.page_events
    WHERE occurred_at >= v_prev_start AND occurred_at < v_start
    GROUP BY session_id
    HAVING sum(active_seconds) > 0
  ) s;

  -- Downloads
  SELECT count(*) INTO v_dl_total FROM public.download_events WHERE occurred_at >= v_start;
  SELECT count(*) INTO v_prev_dl_total FROM public.download_events WHERE occurred_at >= v_prev_start AND occurred_at < v_start;

  -- Assinantes
  SELECT
    count(*) FILTER (WHERE status = 'active'),
    count(*) FILTER (WHERE status = 'active' AND created_at >= v_start),
    count(*) FILTER (WHERE status = 'unsubscribed'),
    count(*) FILTER (WHERE status = 'active' AND pref_feed),
    count(*) FILTER (WHERE status = 'active' AND pref_boletins_free)
  INTO v_sub_active, v_sub_new, v_sub_unsub, v_sub_feed, v_sub_boletins
  FROM public.subscribers;

  -- Série temporal agregada por Dia / Mês / Semestre / Ano
  SELECT coalesce(jsonb_agg(row_to_json(t) ORDER BY t.bucket_sort), '[]'::jsonb)
  INTO v_series
  FROM (
    SELECT
      CASE v_gran
        WHEN 'day' THEN to_char(occurred_at AT TIME ZONE v_tz, 'YYYY-MM-DD')
        WHEN 'month' THEN to_char(date_trunc('month', occurred_at AT TIME ZONE v_tz), 'YYYY-MM')
        WHEN 'semester' THEN to_char(occurred_at AT TIME ZONE v_tz, 'YYYY') || '-S' || CASE WHEN extract(month FROM occurred_at AT TIME ZONE v_tz) <= 6 THEN '1' ELSE '2' END
        ELSE to_char(occurred_at AT TIME ZONE v_tz, 'YYYY')
      END AS bucket_sort,
      CASE v_gran
        WHEN 'day' THEN to_char(occurred_at AT TIME ZONE v_tz, 'DD/MM')
        WHEN 'month' THEN to_char(date_trunc('month', occurred_at AT TIME ZONE v_tz), 'MM/YYYY')
        WHEN 'semester' THEN 'S' || CASE WHEN extract(month FROM occurred_at AT TIME ZONE v_tz) <= 6 THEN '1/' ELSE '2/' END || to_char(occurred_at AT TIME ZONE v_tz, 'YYYY')
        ELSE to_char(occurred_at AT TIME ZONE v_tz, 'YYYY')
      END AS label,
      count(*) AS pageviews,
      count(DISTINCT visitor_id) AS visitors,
      coalesce(round(avg(NULLIF(active_seconds, 0))), 0) AS avg_sec
    FROM public.page_events
    WHERE occurred_at >= v_start
    GROUP BY 1, 2
  ) t;

  -- Série de novos cadastros
  SELECT coalesce(jsonb_agg(row_to_json(t) ORDER BY t.bucket_sort), '[]'::jsonb)
  INTO v_sub_series
  FROM (
    SELECT
      CASE v_gran
        WHEN 'day' THEN to_char(created_at AT TIME ZONE v_tz, 'YYYY-MM-DD')
        WHEN 'month' THEN to_char(date_trunc('month', created_at AT TIME ZONE v_tz), 'YYYY-MM')
        WHEN 'semester' THEN to_char(created_at AT TIME ZONE v_tz, 'YYYY') || '-S' || CASE WHEN extract(month FROM created_at AT TIME ZONE v_tz) <= 6 THEN '1' ELSE '2' END
        ELSE to_char(created_at AT TIME ZONE v_tz, 'YYYY')
      END AS bucket_sort,
      CASE v_gran
        WHEN 'day' THEN to_char(created_at AT TIME ZONE v_tz, 'DD/MM')
        WHEN 'month' THEN to_char(date_trunc('month', created_at AT TIME ZONE v_tz), 'MM/YYYY')
        WHEN 'semester' THEN 'S' || CASE WHEN extract(month FROM created_at AT TIME ZONE v_tz) <= 6 THEN '1/' ELSE '2/' END || to_char(created_at AT TIME ZONE v_tz, 'YYYY')
        ELSE to_char(created_at AT TIME ZONE v_tz, 'YYYY')
      END AS label,
      count(*) AS signups
    FROM public.subscribers
    WHERE created_at >= v_start
    GROUP BY 1, 2
  ) t;

  -- Ranking de Downloads por arquivo
  SELECT coalesce(jsonb_agg(row_to_json(t)), '[]'::jsonb)
  INTO v_downloads
  FROM (
    SELECT
      file_name,
      category,
      max(file_ext) AS file_ext,
      count(*) FILTER (WHERE action_type = 'download') AS downloads,
      count(*) FILTER (WHERE action_type = 'view_pdf') AS views_pdf,
      count(*) AS total_interactions,
      max(occurred_at) AS last_at
    FROM public.download_events
    WHERE occurred_at >= v_start
    GROUP BY file_name, category
    ORDER BY total_interactions DESC, last_at DESC
    LIMIT 30
  ) t;

  -- Downloads por categoria
  SELECT coalesce(jsonb_agg(row_to_json(t)), '[]'::jsonb)
  INTO v_dl_categories
  FROM (
    SELECT category, count(*) AS total
    FROM public.download_events
    WHERE occurred_at >= v_start
    GROUP BY category
    ORDER BY total DESC
  ) t;

  -- Páginas / Seções do Portal
  SELECT coalesce(jsonb_agg(row_to_json(t)), '[]'::jsonb)
  INTO v_pages
  FROM (
    SELECT
      page_key,
      coalesce(nullif(section_key, ''), 'geral') AS section_key,
      count(*) AS views,
      count(DISTINCT visitor_id) AS visitors,
      coalesce(round(avg(NULLIF(active_seconds, 0))), 0) AS avg_sec
    FROM public.page_events
    WHERE occurred_at >= v_start
    GROUP BY page_key, coalesce(nullif(section_key, ''), 'geral')
    ORDER BY views DESC
    LIMIT 20
  ) t;

  -- Top Matérias do Feed
  SELECT coalesce(jsonb_agg(row_to_json(t)), '[]'::jsonb)
  INTO v_posts
  FROM (
    SELECT
      post_id,
      coalesce(nullif(max(post_title), ''), post_id) AS post_title,
      count(*) AS views,
      count(DISTINCT visitor_id) AS visitors,
      coalesce(round(avg(NULLIF(active_seconds, 0))), 0) AS avg_sec
    FROM public.page_events
    WHERE occurred_at >= v_start AND post_id <> ''
    GROUP BY post_id
    ORDER BY views DESC
    LIMIT 15
  ) t;

  -- Dispositivos
  SELECT coalesce(jsonb_agg(row_to_json(t)), '[]'::jsonb)
  INTO v_devices
  FROM (
    SELECT device_type, count(*) AS total
    FROM public.page_events
    WHERE occurred_at >= v_start
    GROUP BY device_type
    ORDER BY total DESC
  ) t;

  -- Origens / Canais
  SELECT coalesce(jsonb_agg(row_to_json(t)), '[]'::jsonb)
  INTO v_referrers
  FROM (
    SELECT
      CASE
        WHEN utm_source <> '' THEN 'campanha:' || utm_source
        WHEN referrer_host = '' THEN 'direto'
        ELSE referrer_host
      END AS source_label,
      count(*) AS views,
      count(DISTINCT visitor_id) AS visitors
    FROM public.page_events
    WHERE occurred_at >= v_start
    GROUP BY 1
    ORDER BY views DESC
    LIMIT 12
  ) t;

  -- Histórico de disparos Brevo
  SELECT coalesce(jsonb_agg(row_to_json(t)), '[]'::jsonb)
  INTO v_dispatches
  FROM (
    SELECT content_type, content_key, subject, recipients_count, sent_ok, sent_fail, sent_at
    FROM public.email_dispatches
    WHERE coalesce((details_json->>'baseline')::boolean, false) = false
    ORDER BY sent_at DESC
    LIMIT 20
  ) t;

  RETURN jsonb_build_object(
    'ok', true,
    'granularity', v_gran,
    'days_back', v_days,
    'kpis', jsonb_build_object(
      'pageviews', v_pv,
      'prev_pageviews', v_prev_pv,
      'unique_visitors', v_uv,
      'prev_unique_visitors', v_prev_uv,
      'returning_pct', CASE WHEN v_uv > 0 THEN round((v_returning_uv::numeric / v_uv) * 100, 1) ELSE 0 END,
      'avg_session_sec', v_avg_session_sec,
      'prev_avg_session_sec', v_prev_avg_session_sec,
      'avg_page_sec', v_avg_page_sec,
      'downloads_total', v_dl_total,
      'prev_downloads_total', v_prev_dl_total,
      'subscribers_active', v_sub_active,
      'subscribers_new', v_sub_new,
      'subscribers_unsub', v_sub_unsub,
      'subscribers_feed', v_sub_feed,
      'subscribers_boletins', v_sub_boletins
    ),
    'traffic_series', v_series,
    'subscribers_series', v_sub_series,
    'downloads_ranking', v_downloads,
    'downloads_categories', v_dl_categories,
    'pages_ranking', v_pages,
    'posts_ranking', v_posts,
    'devices', v_devices,
    'referrers', v_referrers,
    'dispatches', v_dispatches
  );
END;
$$;

CREATE OR REPLACE FUNCTION public.rpc_admin_export_subscribers(p_admin_token text)
RETURNS jsonb
LANGUAGE plpgsql
SECURITY DEFINER
SET search_path = public
AS $$
DECLARE
  v_rows jsonb;
BEGIN
  IF NOT public._jet_is_valid_admin_token(p_admin_token) THEN
    RETURN jsonb_build_object('ok', false, 'error', 'Token administrativo inválido.');
  END IF;

  SELECT coalesce(jsonb_agg(row_to_json(t)), '[]'::jsonb)
  INTO v_rows
  FROM (
    SELECT email, name, status, pref_feed, pref_boletins_free, plan_tier, source_page, created_at
    FROM public.subscribers
    ORDER BY created_at DESC
  ) t;

  RETURN jsonb_build_object('ok', true, 'subscribers', v_rows);
END;
$$;

GRANT EXECUTE ON FUNCTION public.rpc_admin_verify_token(text) TO anon, authenticated;
GRANT EXECUTE ON FUNCTION public.rpc_admin_dashboard(text, text, integer) TO anon, authenticated;
GRANT EXECUTE ON FUNCTION public.rpc_admin_export_subscribers(text) TO anon, authenticated;

-- ------------------------------------------------------------------------------
-- 5. TOKEN PRIVADO INICIAL DO PAINEL ANALYTICS (TROQUE ANTES DE USAR EM PRODUÇÃO!)
-- ------------------------------------------------------------------------------
-- Exemplo abaixo grava o hash SHA-256 de um token de exemplo somente se ainda
-- não houver token configurado. Para definir seu token definitivo, rode no SQL Editor:
--   INSERT INTO public.admin_settings (key, value_text)
--   VALUES ('analytics_token_sha256', encode(digest('SUA_CHAVE_SECRETA_AQUI', 'sha256'), 'hex'))
--   ON CONFLICT (key) DO UPDATE SET value_text = EXCLUDED.value_text, updated_at = now();
-- ------------------------------------------------------------------------------
INSERT INTO public.admin_settings (key, value_text)
VALUES (
  'analytics_token_sha256',
  encode(extensions.digest(convert_to('TROQUE_ESTE_TOKEN_IMEDIATAMENTE', 'UTF8'), 'sha256'), 'hex')
)
ON CONFLICT (key) DO NOTHING;
