# Pinned so the nginx version is visible and bumped deliberately. 1.31.10 fixes
# CVE-2026-118899 (TLS 1.3 request-body infinite loop), which affected prod on 1.31.5.
FROM nginx:1.31.10-alpine

COPY /static/build/ /usr/share/nginx/html/

COPY /nginx.conf /etc/nginx/nginx.conf

COPY /ssl/ /etc/ssl/
