from odoo import fields, models


class Winery(models.Model):
    _name = 'winery'

    parent_id = fields.Many2one('winery')
    planted = fields.Date()

    def where(self):
        here = self._where_calc([])
        #^type Query

        with __odoolsp_override(18, 0):
            still_here = self._where_calc([])
            #^type Query

        with __odoolsp_override(19, 0):
            unanswered = self._where_calc([])
            #^type None

        after = self._where_calc([])
        #^type Query

    def domains(self):
        self._where_calc([('bogus', '=', 1)])
        #                   ^diag Model `winery` has no field `bogus`

        with __odoolsp_override(19, 0):
            self._where_calc([('bogus', '=', 1)])
            #                   ^diag Model `winery` has no field `bogus`

    def fetched(self):
        rows = self.search_fetch([], ['id'])
        #^type Model("winery")

        with __odoolsp_override(16, 0):
            unavailable = self.search_fetch([], ['id'])
            #^type None
            #                  ^diag Model `winery` has no property `search_fetch`

    def grouped(self):
        self._read_group([], groupby=['parent_id.planted:month'])
        #                                       ^diag Dotted access is not supported in this context
        self._read_group([], groupby=['planted:month'])

        with __odoolsp_override(19, 0):
            self._read_group([], groupby=['parent_id.planted:month'])
            self._read_group([], groupby=['parent_id.bogus'])
            #                                        ^diag Model `winery` has no field `bogus`
            self.read_group([], ['planted'], ['planted:year'])
