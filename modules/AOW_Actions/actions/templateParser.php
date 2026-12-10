<?php
/**
 * SuiteCRM is a customer relationship management program developed by SuiteCRM Ltd.
 * Copyright (C) 2011 - 2025 SuiteCRM Ltd.
 *
 * This program is free software; you can redistribute it and/or modify it under
 * the terms of the GNU Affero General Public License version 3 as published by the
 * Free Software Foundation with the addition of the following permission added
 * to Section 15 as permitted in Section 7(a): FOR ANY PART OF THE COVERED WORK
 * IN WHICH THE COPYRIGHT IS OWNED BY SUITECRM, SUITECRM DISCLAIMS THE
 * WARRANTY OF NON INFRINGEMENT OF THIRD PARTY RIGHTS.
 *
 * This program is distributed in the hope that it will be useful, but WITHOUT
 * ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
 * FOR A PARTICULAR PURPOSE. See the GNU Affero General Public License for more
 * details.
 *
 * You should have received a copy of the GNU Affero General Public License
 * along with this program.  If not, see <http://www.gnu.org/licenses/>.
 *
 * In accordance with Section 7(b) of the GNU Affero General Public License
 * version 3, these Appropriate Legal Notices must retain the display of the
 * "Supercharged by SuiteCRM" logo. If the display of the logos is not reasonably
 * feasible for technical reasons, the Appropriate Legal Notices must display
 * the words "Supercharged by SuiteCRM".
 */

require_once 'modules/AOS_PDF_Templates/templateParser.php';

#[\AllowDynamicProperties]
class aowTemplateParser extends templateParser
{
    public static function parse_template($string, $bean_arr)
    {
        global $beanList;

        $person = [];

        foreach ($bean_arr as $bean_name => $bean_id) {
            $focus = BeanFactory::getBean($bean_name, $bean_id);

            if (!$focus->fetched_row) {

                // We do not want the cached version for a newly created bean, as some data such as date fields and
                // auto increment fields will only be correct after a retrieve operation
                BeanFactory::unregisterBean($bean_name, $bean_id);
                $focus = BeanFactory::getBean($bean_name, $bean_id);
            }

            $string = aowTemplateParser::parse_template_bean($string, strtolower($beanList[$bean_name]), $focus, false);

            if($focus instanceof Person){
                $person[] = $focus;
            }
        }

        if (!empty($person)) {
            $focus = $person[0];
        } else {
            $focus = BeanFactory::newBean('Contacts');
        }
        $string = aowTemplateParser::parse_template_bean($string, 'contact', $focus, false);

        return str_replace(templateParser::DOLLAR_PLACEHOLDER, '$', (string) $string);
    }
}
