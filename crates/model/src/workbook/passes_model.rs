impl crate::workbook::Model {
    pub fn after_skipped(&self, restart_pending: bool) -> bool {
        restart_pending && !self.settings.iteration
    }
}
