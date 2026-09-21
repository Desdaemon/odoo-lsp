from odoo import models


class Winery(models.Model):
    _name = 'winery'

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
            self.search([('bogus', '=', 1)])
            #              ^diag Model `winery` has no field `bogus`
