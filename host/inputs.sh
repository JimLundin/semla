# Sourced by document-based tools after they create $work. Use one immutable
# view throughout a test run, even if the editor saves again in the meantime.
if [ -z "${SEMLA_DOCUMENTS:-}" ]; then
  if [ -f "$root/.semla-view" ]; then
    SEMLA_DOCUMENTS=$root
  else
    SEMLA_DOCUMENTS=$work/documents
    "$root/host/documents.sh" "$SEMLA_DOCUMENTS"
  fi
  export SEMLA_DOCUMENTS
fi
docs=$SEMLA_DOCUMENTS
